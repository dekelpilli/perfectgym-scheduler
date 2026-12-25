// Package app holds the operations behind the user interface and the
// background booking command.
package app

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"slices"
	"sync"
	"sync/atomic"
	"time"

	"github.com/zalando/go-keyring"

	"perfectgym-scheduler/internal/awake"
	"perfectgym-scheduler/internal/booking"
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
	store     *store.Store
	scheduler scheduler.Scheduler

	client atomic.Pointer[perfectgym.Client]

	// mu serialises changes to settings and bookings.
	mu sync.Mutex
}

func New(s *store.Store, sched scheduler.Scheduler) *App {
	return &App{store: s, scheduler: sched}
}

// Session describes the signed-in account and the app's settings.
type Session struct {
	SignedIn    bool   `json:"signedIn"`
	URL         string `json:"url"`
	Login       string `json:"login"`
	WindowHours int    `json:"windowHours"`
	LastClubID  int    `json:"lastClubId"`
	// Requirement is what the computer needs for scheduled bookings to run.
	Requirement string `json:"requirement"`
	Problem     string `json:"problem"`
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

func passwordKey(account store.Account) string { return account.Login + " @ " + account.URL }

func (a *App) session(settings store.Settings) Session {
	return Session{
		URL:         settings.URL,
		Login:       settings.Login,
		WindowHours: settings.WindowHours,
		LastClubID:  settings.LastClubID,
		Requirement: a.scheduler.Requirement(),
	}
}

// Resume signs in with the saved account, if there is one.
func (a *App) Resume() (Session, error) {
	settings, err := a.store.Settings()
	if err != nil {
		return Session{}, err
	}
	session := a.session(settings)
	// This comes first so that tasks follow a moved executable even if signing
	// in fails.
	if err := a.reschedulePending(settings); err != nil {
		session.Problem = err.Error()
	}
	if settings.Login == "" {
		return session, nil
	}
	password, err := keyring.Get(keyringService, passwordKey(settings.Account))
	if errors.Is(err, keyring.ErrNotFound) {
		return session, nil
	}
	if err != nil {
		return session, err
	}
	client := perfectgym.NewClient(settings.URL, settings.Login, password)
	if err := client.Login(context.Background()); err != nil {
		session.Problem = err.Error()
		return session, nil
	}
	a.client.Store(client)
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
	account := store.Account{URL: url, Login: login}
	client := perfectgym.NewClient(url, login, password)
	if err := client.Login(context.Background()); err != nil {
		return Session{}, err
	}
	if err := keyring.Set(keyringService, passwordKey(account), password); err != nil {
		return Session{}, fmt.Errorf("could not save your password: %w", err)
	}
	settings, err := a.updateSettings(func(s *store.Settings) {
		if s.URL != url {
			s.LastClubID = 0
		}
		s.Account = account
	})
	if err != nil {
		return Session{}, err
	}
	a.client.Store(client)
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
	// An unreadable booking file shouldn't prevent signing out.
	bookings, _ := a.bookings()
	for _, b := range bookings {
		if b.State == store.StatePending && b.Account == settings.Account {
			if err := a.CancelBooking(b.ID); err != nil {
				return err
			}
		}
	}
	err = keyring.Delete(keyringService, passwordKey(settings.Account))
	if err != nil && !errors.Is(err, keyring.ErrNotFound) {
		return err
	}
	a.client.Store(nil)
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
	settings, err := a.updateSettings(func(s *store.Settings) { s.WindowHours = hours })
	if err != nil {
		return err
	}
	return a.reschedulePending(settings)
}

func (a *App) currentClient() (*perfectgym.Client, error) {
	client := a.client.Load()
	if client == nil {
		return nil, errSignedOut
	}
	return client, nil
}

// Clubs returns the gym's clubs in alphabetical order.
func (a *App) Clubs() ([]Club, error) {
	client, err := a.currentClient()
	if err != nil {
		return nil, err
	}
	clubs, err := client.Clubs(context.Background())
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
	classes, err := client.Classes(context.Background(), clubID, date)
	if err != nil {
		return nil, err
	}
	// An unreadable booking file shouldn't hide the timetable.
	bookings, _ := a.bookings()
	pending := map[int]string{}
	for _, b := range bookings {
		if isActive(b) && b.Account == settings.Account {
			pending[b.ClassID] = b.ID
		}
	}
	out := []TimetableClass{}
	for _, c := range classes {
		start, err := c.Start(time.Local)
		if err != nil {
			return nil, err
		}
		action, reason := booking.Decide(c, !start.After(time.Now()))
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
	class, err := client.Class(context.Background(), clubID, date, classID)
	if err != nil {
		return "", err
	}
	start, err := class.Start(time.Local)
	if err != nil {
		return "", err
	}
	action, reason := booking.Decide(class, !start.After(time.Now()))
	switch {
	case action == booking.ActionBooked || action == booking.ActionWaitlisted:
		return "", errors.New("you already have a place or are on the waitlist")
	case action == booking.ActionStarted:
		return "", errors.New("this class has already started")
	case action == booking.ActionJoinWaitlist && !waitlist:
		return "", errors.New("the last place has just gone, but you can still join the waitlist")
	case action == booking.ActionSchedule:
		return "", errors.New("booking hasn't opened for this class yet")
	case action == booking.ActionNone:
		return "", fmt.Errorf("this class can't be booked: %s", reason)
	}
	if err := client.Book(context.Background(), clubID, classID); err != nil {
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
	class, err := client.Class(context.Background(), clubID, date, classID)
	if err != nil {
		return err
	}
	start, err := class.Start(time.Local)
	if err != nil {
		return err
	}
	if action, _ := booking.Decide(class, !start.After(time.Now())); action != booking.ActionSchedule {
		return errors.New("this class no longer needs scheduling; refresh the list to see what has changed")
	}

	a.mu.Lock()
	defer a.mu.Unlock()
	settings, err := a.store.Settings()
	if err != nil {
		return err
	}
	// An unreadable booking file shouldn't prevent scheduling others.
	bookings, _ := a.bookings()
	for _, b := range bookings {
		if isActive(b) && b.ClassID == classID && b.Account == settings.Account {
			return errors.New("this class is already scheduled")
		}
	}
	b := store.Booking{
		Account: settings.Account, ID: store.NewID(),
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
func (a *App) reschedulePending(settings store.Settings) error {
	a.mu.Lock()
	defer a.mu.Unlock()
	bookings, err := a.bookings()
	errs := []error{err}
	for _, b := range bookings {
		if b.State != store.StatePending {
			continue
		}
		// Creating the earlier tasks takes long enough for this one to have started.
		b, err := a.store.Booking(b.ID)
		if err != nil {
			errs = append(errs, err)
			continue
		}
		if settle(b).State != store.StatePending {
			continue
		}
		if b.Account == settings.Account {
			b.OpensAt = booking.OpensAt(b.Start.Local(), settings.WindowHours)
			errs = append(errs, a.store.SaveBooking(b))
		}
		errs = append(errs, a.scheduler.Schedule(taskFor(b)))
	}
	return errors.Join(errs...)
}

// Bookings returns scheduled bookings: upcoming soonest first, then past ones
// most recent first.
func (a *App) Bookings() ([]Booking, error) {
	bookings, err := a.bookings()
	// Resume reports unreadable booking files, which shouldn't hide the others.
	if err != nil && len(bookings) == 0 {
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
		for _, entry := range b.Log {
			view.Log = append(view.Log, LogEntry{Time: entry.Time.Format(time.RFC3339), Message: entry.Message})
		}
		out = append(out, view)
	}
	return out, nil
}

// bookings reads all bookings, marking those which can no longer finish.
func (a *App) bookings() ([]store.Booking, error) {
	bookings, err := a.store.Bookings()
	for i := range bookings {
		bookings[i] = settle(bookings[i])
	}
	return bookings, err
}

// settle marks a booking as failed if its task never ran or never finished.
func settle(b store.Booking) store.Booking {
	switch {
	case b.State == store.StatePending && !b.Start.After(time.Now()):
		b.State = store.StateFailed
		b.Outcome = "Missed: the computer was off, asleep or signed out when booking opened."
	case b.State == store.StateRunning && time.Since(b.UpdatedAt) >= staleAfter:
		b.State = store.StateFailed
		b.Outcome = "Interrupted before it finished. Check the class to see if you're booked."
	}
	return b
}

func isActive(b store.Booking) bool {
	return b.State == store.StatePending || b.State == store.StateRunning
}

func (a *App) CancelBooking(id string) error {
	a.mu.Lock()
	defer a.mu.Unlock()
	b, err := a.store.Booking(id)
	if err != nil {
		return err
	}
	if settle(b).State != store.StatePending {
		return errors.New("this booking has already started, so it can't be cancelled")
	}
	// Saving first means that the task does nothing if it starts meanwhile.
	b.State, b.Outcome = store.StateCancelled, "Cancelled."
	if err := a.store.SaveBooking(b); err != nil {
		return err
	}
	return a.scheduler.Remove(id)
}

// RunBooking carries out a scheduled booking in the background, then removes
// its task. It does nothing if started well before booking opens.
func RunBooking(s *store.Store, sched scheduler.Scheduler, notify func(title, body string) error, id string) error {
	b, err := s.Booking(id)
	if errors.Is(err, fs.ErrNotExist) {
		return sched.Remove(id)
	}
	if err != nil {
		return err
	}
	if !isActive(settle(b)) {
		return sched.Remove(id)
	}
	const tolerance = time.Minute
	if time.Until(b.OpensAt) > booking.LeadTime+tolerance {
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
	// The operating system runs one process per task, so a booking which is
	// already running was interrupted, such as by a restart.
	started := "Started."
	if b.State == store.StateRunning {
		started = "Restarted after an interruption."
	}
	b.State = store.StateRunning
	log(started)

	password, err := keyring.Get(keyringService, passwordKey(b.Account))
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
	if notifyErr := notify(title, body); notifyErr != nil {
		log(fmt.Sprintf("Could not show a notification: %v.", notifyErr))
	}
	return errors.Join(err, sched.Remove(id))
}
