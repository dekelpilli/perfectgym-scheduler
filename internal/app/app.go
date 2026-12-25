// Package app holds the operations behind the user interface and the
// background booking command.
package app

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"sync"
	"time"

	"github.com/zalando/go-keyring"

	"perfectgym-scheduler/internal/awake"
	"perfectgym-scheduler/internal/booking"
	"perfectgym-scheduler/internal/notify"
	"perfectgym-scheduler/internal/perfectgym"
	"perfectgym-scheduler/internal/scheduler"
	"perfectgym-scheduler/internal/store"
)

const (
	keyringService = "perfectgym-scheduler"
	maxWindowHours = 24 * 60
	// staleAfter is longer than a healthy booking goes between saves.
	staleAfter = 30 * time.Minute
)

var errSignedOut = errors.New("sign in first")

type App struct {
	ctx       context.Context
	store     *store.Store
	scheduler scheduler.Scheduler

	mu     sync.Mutex
	client *perfectgym.Client
}

func New(s *store.Store, sched scheduler.Scheduler) *App {
	return &App{ctx: context.Background(), store: s, scheduler: sched}
}

// Session describes the signed-in account and the app's settings.
type Session struct {
	SignedIn         bool   `json:"signedIn"`
	URL              string `json:"url"`
	Login            string `json:"login"`
	WindowHours      int    `json:"windowHours"`
	LastClubID       int    `json:"lastClubId"`
	SchedulingActive bool   `json:"schedulingActive"`
	Problem          string `json:"problem"`
}

type Club struct {
	ID   int    `json:"id"`
	Name string `json:"name"`
}

// TimetableClass is a class as shown in the timetable.
type TimetableClass struct {
	ID        int    `json:"id"`
	Name      string `json:"name"`
	Trainer   string `json:"trainer"`
	Start     string `json:"start"`
	Minutes   int    `json:"minutes"`
	Limit     int    `json:"limit"`
	Available int    `json:"available"`
	Action    string `json:"action"`
	Reason    string `json:"reason"`
	OpensAt   string `json:"opensAt"`
	// ScheduledID is the pending booking for this class, if there is one.
	ScheduledID string `json:"scheduledId"`
}

type LogEntry struct {
	Time    string `json:"time"`
	Message string `json:"message"`
}

type Booking struct {
	ID           string     `json:"id"`
	ClubName     string     `json:"clubName"`
	ClassName    string     `json:"className"`
	Trainer      string     `json:"trainer"`
	Start        string     `json:"start"`
	OpensAt      string     `json:"opensAt"`
	JoinWaitlist bool       `json:"joinWaitlist"`
	State        string     `json:"state"`
	Outcome      string     `json:"outcome"`
	Log          []LogEntry `json:"log"`
}

func passwordKey(url, login string) string { return login + " @ " + url }

func (a *App) session(settings store.Settings) Session {
	return Session{
		URL:              settings.URL,
		Login:            settings.Login,
		WindowHours:      settings.WindowHours,
		LastClubID:       settings.LastClubID,
		SchedulingActive: a.scheduler.Active(),
	}
}

// Resume signs in with the saved account, if there is one.
func (a *App) Resume() (Session, error) {
	settings, err := a.store.Settings()
	if err != nil {
		return Session{}, err
	}
	session := a.session(settings)
	if settings.Login == "" {
		return session, nil
	}
	password, err := keyring.Get(keyringService, passwordKey(settings.URL, settings.Login))
	if errors.Is(err, keyring.ErrNotFound) {
		return session, nil
	}
	if err != nil {
		return session, err
	}
	client := perfectgym.NewClient(settings.URL, settings.Login, password)
	if err := client.Login(a.ctx); err != nil {
		session.Problem = err.Error()
		return session, nil
	}
	a.setClient(client)
	if err := a.reschedulePending(settings.WindowHours); err != nil {
		session.Problem = err.Error()
	}
	session.SignedIn = true
	return session, nil
}

func (a *App) SignIn(url, login, password string) (Session, error) {
	url, err := perfectgym.NormaliseURL(url)
	if err != nil {
		return Session{}, err
	}
	if login == "" || password == "" {
		return Session{}, errors.New("enter your login and password")
	}
	client := perfectgym.NewClient(url, login, password)
	if err := client.Login(a.ctx); err != nil {
		return Session{}, err
	}
	if err := keyring.Set(keyringService, passwordKey(url, login), password); err != nil {
		return Session{}, fmt.Errorf("could not save your password: %w", err)
	}
	settings, err := a.updateSettings(func(s *store.Settings) {
		if s.URL != url {
			s.LastClubID = 0
		}
		s.URL, s.Login = url, login
	})
	if err != nil {
		return Session{}, err
	}
	a.setClient(client)
	session := a.session(settings)
	session.SignedIn = true
	return session, nil
}

// SignOut forgets the password and cancels bookings, which can't run without it.
func (a *App) SignOut() error {
	settings, err := a.store.Settings()
	if err != nil {
		return err
	}
	bookings, err := a.store.Bookings()
	if err != nil {
		return err
	}
	for _, b := range bookings {
		if b.State == store.StatePending && b.URL == settings.URL && b.Login == settings.Login {
			if err := a.CancelBooking(b.ID); err != nil {
				return err
			}
		}
	}
	err = keyring.Delete(keyringService, passwordKey(settings.URL, settings.Login))
	if err != nil && !errors.Is(err, keyring.ErrNotFound) {
		return err
	}
	a.setClient(nil)
	_, err = a.updateSettings(func(s *store.Settings) { s.Login = "" })
	return err
}

func (a *App) updateSettings(change func(*store.Settings)) (store.Settings, error) {
	a.mu.Lock()
	defer a.mu.Unlock()
	settings, err := a.store.Settings()
	if err != nil {
		return settings, err
	}
	change(&settings)
	return settings, a.store.SaveSettings(settings)
}

// RememberClub records the club to show first next time.
func (a *App) RememberClub(clubID int) error {
	_, err := a.updateSettings(func(s *store.Settings) { s.LastClubID = clubID })
	return err
}

// SetWindowHours changes how long before a class booking opens, and moves
// pending bookings to match.
func (a *App) SetWindowHours(hours int) error {
	if hours < 1 || hours > maxWindowHours {
		return fmt.Errorf("enter a number of hours between 1 and %d", maxWindowHours)
	}
	if _, err := a.updateSettings(func(s *store.Settings) { s.WindowHours = hours }); err != nil {
		return err
	}
	return a.reschedulePending(hours)
}

func (a *App) setClient(client *perfectgym.Client) {
	a.mu.Lock()
	defer a.mu.Unlock()
	a.client = client
}

func (a *App) currentClient() (*perfectgym.Client, error) {
	a.mu.Lock()
	defer a.mu.Unlock()
	if a.client == nil {
		return nil, errSignedOut
	}
	return a.client, nil
}

// Clubs returns the gym's clubs in alphabetical order.
func (a *App) Clubs() ([]Club, error) {
	client, err := a.currentClient()
	if err != nil {
		return nil, err
	}
	clubs, err := client.Clubs(a.ctx)
	if err != nil {
		return nil, err
	}
	out := []Club{}
	for _, c := range clubs {
		out = append(out, Club{ID: c.ID, Name: c.Name})
	}
	return out, nil
}

func (a *App) Classes(clubID int, date string) ([]TimetableClass, error) {
	client, err := a.currentClient()
	if err != nil {
		return nil, err
	}
	settings, err := a.store.Settings()
	if err != nil {
		return nil, err
	}
	classes, err := client.Classes(a.ctx, clubID, date)
	if err != nil {
		return nil, err
	}
	// An unreadable booking file shouldn't hide the timetable.
	bookings, _ := a.store.Bookings()
	pending := map[int]string{}
	for _, b := range bookings {
		if isActive(b) && b.URL == settings.URL && b.Login == settings.Login {
			pending[b.ClassID] = b.ID
		}
	}
	out := []TimetableClass{}
	for _, c := range classes {
		start, err := c.Start(time.Local)
		if err != nil {
			return nil, err
		}
		action, reason := booking.Decide(c)
		if action != booking.ActionNone && !start.After(time.Now()) {
			action, reason = booking.ActionNone, "Started"
		}
		view := TimetableClass{
			ID: c.ID, Name: c.Name, Trainer: c.Trainer,
			Start:   start.Format(time.RFC3339),
			Minutes: perfectgym.Minutes(c.Duration),
			Limit:   c.BookingIndicator.Limit, Available: c.BookingIndicator.Available,
			Action: string(action), Reason: reason,
			ScheduledID: pending[c.ID],
		}
		if action == booking.ActionSchedule {
			view.OpensAt = booking.OpensAt(start, settings.WindowHours).Format(time.RFC3339)
		}
		out = append(out, view)
	}
	return out, nil
}

// Book books a class now, or joins its waitlist if waitlist is set. It returns
// a sentence describing the result.
func (a *App) Book(clubID int, date string, classID int, waitlist bool) (string, error) {
	client, err := a.currentClient()
	if err != nil {
		return "", err
	}
	class, err := client.Class(a.ctx, clubID, date, classID)
	if err != nil {
		return "", err
	}
	action, reason := booking.Decide(class)
	switch {
	case action == booking.ActionJoinWaitlist && !waitlist:
		return "", errors.New("the last place has just gone, but you can still join the waitlist")
	case action == booking.ActionSchedule:
		return "", errors.New("booking hasn't opened for this class yet")
	case action == booking.ActionNone:
		return "", fmt.Errorf("this class can't be booked: %s", reason)
	}
	if err := client.Book(a.ctx, clubID, classID); err != nil {
		return "", err
	}
	if action == booking.ActionJoinWaitlist {
		return "Joined the waitlist for " + class.Name, nil
	}
	return "Booked " + class.Name, nil
}

// Schedule arranges for a class to be booked when its window opens.
func (a *App) Schedule(clubID int, clubName, date string, classID int, joinWaitlist bool) error {
	client, err := a.currentClient()
	if err != nil {
		return err
	}
	class, err := client.Class(a.ctx, clubID, date, classID)
	if err != nil {
		return err
	}
	if action, _ := booking.Decide(class); action != booking.ActionSchedule {
		return errors.New("this class no longer needs scheduling; refresh the list to see what has changed")
	}
	start, err := class.Start(time.Local)
	if err != nil {
		return err
	}

	a.mu.Lock()
	defer a.mu.Unlock()
	settings, err := a.store.Settings()
	if err != nil {
		return err
	}
	bookings, err := a.store.Bookings()
	if err != nil {
		return err
	}
	for _, b := range bookings {
		if isActive(b) && b.ClassID == classID && b.URL == settings.URL && b.Login == settings.Login {
			return errors.New("this class is already scheduled")
		}
	}
	b := store.Booking{
		ID: store.NewID(), URL: settings.URL, Login: settings.Login,
		ClubID: clubID, ClubName: clubName,
		ClassID: classID, ClassName: class.Name, Trainer: class.Trainer,
		Start: start, OpensAt: booking.OpensAt(start, settings.WindowHours),
		JoinWaitlist: joinWaitlist, State: store.StatePending,
	}
	if err := a.store.SaveBooking(b); err != nil {
		return err
	}
	if err := a.scheduler.Schedule(taskFor(b)); err != nil {
		b.State, b.Outcome = store.StateFailed, "Could not be scheduled."
		return errors.Join(err, a.store.SaveBooking(b))
	}
	return nil
}

func taskFor(b store.Booking) scheduler.Task {
	runAt := b.OpensAt.Add(-booking.LeadTime)
	if soonest := time.Now().Add(time.Minute); runAt.Before(soonest) {
		runAt = soonest
	}
	return scheduler.Task{BookingID: b.ID, RunAt: runAt, Expires: b.Start}
}

// reschedulePending recreates pending tasks, so that they follow the current
// booking window and location of the executable.
func (a *App) reschedulePending(windowHours int) error {
	a.mu.Lock()
	defer a.mu.Unlock()
	bookings, err := a.store.Bookings()
	errs := []error{err}
	for _, b := range bookings {
		if b.State != store.StatePending || !b.Start.After(time.Now()) {
			continue
		}
		b.OpensAt = booking.OpensAt(b.Start.Local(), windowHours)
		errs = append(errs, a.store.SaveBooking(b), a.scheduler.Schedule(taskFor(b)))
	}
	return errors.Join(errs...)
}

// Bookings returns scheduled bookings: upcoming soonest first, then past ones
// most recent first.
func (a *App) Bookings() ([]Booking, error) {
	bookings, err := a.store.Bookings()
	if err != nil {
		return nil, err
	}
	slices.SortFunc(bookings, func(x, y store.Booking) int {
		switch xActive, yActive := isActive(x), isActive(y); {
		case xActive && yActive:
			return x.OpensAt.Compare(y.OpensAt)
		case xActive:
			return -1
		case yActive:
			return 1
		}
		return y.UpdatedAt.Compare(x.UpdatedAt)
	})
	out := []Booking{}
	for _, b := range bookings {
		view := Booking{
			ID: b.ID, ClubName: b.ClubName, ClassName: b.ClassName, Trainer: b.Trainer,
			Start: b.Start.Format(time.RFC3339), OpensAt: b.OpensAt.Format(time.RFC3339),
			JoinWaitlist: b.JoinWaitlist, State: string(b.State), Outcome: b.Outcome,
			Log: []LogEntry{},
		}
		if !isActive(b) {
			switch b.State {
			case store.StatePending:
				view.State = string(store.StateFailed)
				view.Outcome = "Missed: the computer was off or signed out when booking opened."
			case store.StateRunning:
				view.State = string(store.StateFailed)
				view.Outcome = "Interrupted before it finished. Check the class to see if you're booked."
			}
		}
		for _, entry := range b.Log {
			view.Log = append(view.Log, LogEntry{Time: entry.Time.Format(time.RFC3339), Message: entry.Message})
		}
		out = append(out, view)
	}
	return out, nil
}

func isActive(b store.Booking) bool {
	switch b.State {
	case store.StatePending:
		return b.Start.After(time.Now())
	case store.StateRunning:
		return time.Since(b.UpdatedAt) < staleAfter
	}
	return false
}

func (a *App) CancelBooking(id string) error {
	a.mu.Lock()
	defer a.mu.Unlock()
	b, err := a.store.Booking(id)
	if err != nil {
		return err
	}
	if b.State != store.StatePending {
		return errors.New("this booking has already started, so it can't be cancelled")
	}
	if err := a.scheduler.Cancel(id); err != nil {
		return err
	}
	b.State, b.Outcome = store.StateCancelled, "Cancelled."
	return a.store.SaveBooking(b)
}

// RunBooking carries out a scheduled booking in the background.
func RunBooking(s *store.Store, id string) error {
	b, err := s.Booking(id)
	if err != nil {
		return err
	}
	if b.State != store.StatePending {
		return nil
	}
	log := func(message string) {
		if n := len(b.Log); n > 0 && b.Log[n-1].Message == message {
			return
		}
		b.Log = append(b.Log, store.LogEntry{Time: time.Now(), Message: message})
		// The booking matters more than its log.
		_ = s.SaveBooking(b)
	}
	defer awake.Keep()()
	b.State = store.StateRunning
	log("Started.")

	password, err := keyring.Get(keyringService, passwordKey(b.URL, b.Login))
	if err != nil {
		b.State, b.Outcome = store.StateFailed, "Your saved password could not be read. Sign in again."
	} else {
		client := perfectgym.NewClient(b.URL, b.Login, password)
		b.State, b.Outcome = booking.Run(context.Background(), client, booking.SystemClock{}, b, log)
	}
	log(b.Outcome)
	err = s.SaveBooking(b)
	title := map[store.State]string{
		store.StateBooked:     "Class booked",
		store.StateWaitlisted: "Joined the waitlist",
	}[b.State]
	if title == "" {
		title = "Class not booked"
	}
	body := fmt.Sprintf("%s, %s. %s", b.ClassName, b.Start.Local().Format("Mon 2 Jan 15:04"), b.Outcome)
	return errors.Join(err, notify.Show(title, body))
}
