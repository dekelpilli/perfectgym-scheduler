package app

import (
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/zalando/go-keyring"

	"perfectgym-scheduler/internal/perfectgym"
	"perfectgym-scheduler/internal/scheduler"
	"perfectgym-scheduler/internal/store"
)

type fakeScheduler struct{ tasks map[string]scheduler.Task }

func (f *fakeScheduler) Requirement() string { return "Stay on." }
func (f *fakeScheduler) Schedule(t scheduler.Task) error {
	f.tasks[t.BookingID] = t
	return nil
}
func (f *fakeScheduler) Remove(id string) error {
	delete(f.tasks, id)
	return nil
}

// noNotifications behaves like a desktop without a notification service.
func noNotifications(string, string) error { return errors.New("no notification service") }

type gym struct {
	status, reason string
	start          time.Time
	booked         int
}

func (g *gym) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	body, _ := io.ReadAll(r.Body)
	switch {
	case strings.HasSuffix(r.URL.Path, "/Login"):
		if !strings.Contains(string(body), `"secret"`) {
			w.WriteHeader(http.StatusUnauthorized)
			return
		}
		w.Header().Set("jwt-token", "token")
	case strings.HasSuffix(r.URL.Path, "/DailyClasses"):
		class := map[string]any{
			"Id": 7, "Name": "Body Pump", "Status": g.status, "StatusReason": g.reason,
			"StartTime": g.start.Format(perfectgym.TimeLayout), "Duration": "PT45M",
		}
		_ = json.NewEncoder(w).Encode(map[string]any{"CalendarData": []any{map[string]any{"Classes": []any{class}}}})
	case strings.HasSuffix(r.URL.Path, "/BookClass"):
		g.booked++
		g.status = "Booked"
		fmt.Fprint(w, "{}")
	}
}

func setup(t *testing.T) (*App, *gym, *fakeScheduler, *store.Store, string) {
	keyring.MockInit()
	g := &gym{status: "Unavailable", reason: "Too soon to book", start: time.Now().Add(72 * time.Hour).Truncate(time.Second)}
	server := httptest.NewServer(g)
	t.Cleanup(server.Close)
	s, err := store.New(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	sched := &fakeScheduler{tasks: map[string]scheduler.Task{}}
	a := New(s, sched)
	if _, err := a.SignIn(server.URL, "me", "wrong"); err == nil {
		t.Fatal("signed in with the wrong password")
	}
	if session, err := a.SignIn(server.URL, "me", "secret"); err != nil || !session.SignedIn || session.WindowHours != 46 {
		t.Fatalf("sign in: %+v, %v", session, err)
	}
	return a, g, sched, s, g.start.Format(time.DateOnly)
}

func TestScheduleThenRunInBackground(t *testing.T) {
	a, g, sched, s, date := setup(t)
	if err := a.Schedule(1, "Carnegie", date, 7, true); err != nil {
		t.Fatal(err)
	}
	if err := a.Schedule(1, "Carnegie", date, 7, true); err == nil {
		t.Error("scheduled the same class twice")
	}
	classes, err := a.Classes(1, date)
	if err != nil || classes[0].ScheduledID == "" {
		t.Fatalf("classes = %+v, %v", classes, err)
	}
	id := classes[0].ScheduledID
	if want := g.start.Add(-46*time.Hour - 2*time.Minute); !sched.tasks[id].RunAt.Equal(want) {
		t.Errorf("runs at %v, want %v", sched.tasks[id].RunAt, want)
	}

	if err := a.SetWindowHours(24); err != nil {
		t.Fatal(err)
	}
	if want := g.start.Add(-24*time.Hour - 2*time.Minute); !sched.tasks[id].RunAt.Equal(want) {
		t.Errorf("after changing the window, runs at %v, want %v", sched.tasks[id].RunAt, want)
	}

	g.status, g.reason = "Bookable", ""
	if err := RunBooking(s, sched, noNotifications, id); err != nil || g.booked != 0 || len(sched.tasks) != 1 {
		t.Fatalf("running early: %v, %d requests, tasks = %v", err, g.booked, sched.tasks)
	}
	if err := a.SetWindowHours(73); err != nil {
		t.Fatal(err)
	}
	for range 2 {
		if err := RunBooking(s, sched, noNotifications, id); err != nil {
			t.Fatal(err)
		}
	}
	if len(sched.tasks) != 0 {
		t.Errorf("tasks left behind: %v", sched.tasks)
	}
	bookings, err := a.Bookings()
	if err != nil || bookings[0].State != "booked" || len(bookings[0].Log) == 0 || g.booked != 1 {
		t.Errorf("bookings = %+v, %v after %d requests", bookings, err, g.booked)
	}
	if err := a.CancelBooking(id); err == nil {
		t.Error("cancelled a finished booking")
	}
}

func TestSignOutCancelsPending(t *testing.T) {
	a, _, sched, _, date := setup(t)
	if err := a.Schedule(1, "Carnegie", date, 7, true); err != nil {
		t.Fatal(err)
	}
	if err := a.SignOut(); err != nil {
		t.Fatal(err)
	}
	bookings, _ := a.Bookings()
	if len(sched.tasks) != 0 || bookings[0].State != "cancelled" {
		t.Errorf("tasks = %v, bookings = %+v", sched.tasks, bookings)
	}
	if session, err := a.Resume(); err != nil || session.SignedIn {
		t.Errorf("resumed after signing out: %+v, %v", session, err)
	}
}

func TestRunContinuesAfterInterruption(t *testing.T) {
	a, g, sched, s, date := setup(t)
	if err := a.SetWindowHours(73); err != nil {
		t.Fatal(err)
	}
	if err := a.Schedule(1, "Carnegie", date, 7, true); err != nil {
		t.Fatal(err)
	}
	bookings, _ := s.Bookings()
	b := bookings[0]
	b.State = store.StateRunning
	if err := s.SaveBooking(b); err != nil {
		t.Fatal(err)
	}
	g.status, g.reason = "Bookable", ""
	if err := RunBooking(s, sched, noNotifications, b.ID); err != nil {
		t.Fatal(err)
	}
	if b, err := s.Booking(b.ID); err != nil || b.State != store.StateBooked || g.booked != 1 {
		t.Errorf("booking = %+v, %v after %d requests", b, err, g.booked)
	}
}

func TestResumeReschedulesWithoutConnection(t *testing.T) {
	a, _, sched, s, date := setup(t)
	if err := a.Schedule(1, "Carnegie", date, 7, true); err != nil {
		t.Fatal(err)
	}
	settings, _ := s.Settings()
	settings.URL = "http://127.0.0.1:1"
	if err := s.SaveSettings(settings); err != nil {
		t.Fatal(err)
	}
	if err := keyring.Set(keyringService, passwordKey(settings.Account), "secret"); err != nil {
		t.Fatal(err)
	}
	clear(sched.tasks)
	if session, err := New(s, sched).Resume(); err != nil || session.SignedIn || session.Problem == "" {
		t.Errorf("resumed offline: %+v, %v", session, err)
	}
	if len(sched.tasks) != 1 {
		t.Errorf("tasks = %v", sched.tasks)
	}
}

func TestUnreadableBookingDoesNotBlockOthers(t *testing.T) {
	keyring.MockInit()
	g := &gym{status: "Unavailable", reason: "Too soon to book", start: time.Now().Add(72 * time.Hour).Truncate(time.Second)}
	server := httptest.NewServer(g)
	defer server.Close()
	dir := t.TempDir()
	s, err := store.New(dir)
	if err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "bookings", store.NewID()+".json"), nil, 0o600); err != nil {
		t.Fatal(err)
	}
	a := New(s, &fakeScheduler{tasks: map[string]scheduler.Task{}})
	if _, err := a.SignIn(server.URL, "me", "secret"); err != nil {
		t.Fatal(err)
	}
	if err := a.Schedule(1, "Carnegie", g.start.Format(time.DateOnly), 7, true); err != nil {
		t.Error(err)
	}
	if bookings, err := a.Bookings(); err != nil || len(bookings) != 1 {
		t.Errorf("bookings = %+v, %v", bookings, err)
	}
	if err := a.SignOut(); err != nil {
		t.Error(err)
	}
}

func TestBookDoesNotJoinWaitlistUnasked(t *testing.T) {
	a, g, _, _, date := setup(t)
	g.status, g.reason = "Awaitable", ""
	if _, err := a.Book(1, date, 7, false); err == nil || g.booked != 0 {
		t.Errorf("err = %v, requests = %d", err, g.booked)
	}
	if message, err := a.Book(1, date, 7, true); err != nil || message != "Joined the waitlist for Body Pump" {
		t.Errorf("%q, %v", message, err)
	}
}

func TestStartedAndMissedClasses(t *testing.T) {
	a, g, _, s, _ := setup(t)
	g.status, g.reason, g.start = "Bookable", "", time.Now().Add(-time.Minute)
	classes, err := a.Classes(1, g.start.Format(time.DateOnly))
	if err != nil || classes[0].Action != "started" {
		t.Errorf("classes = %+v, %v", classes, err)
	}
	if err := s.SaveBooking(store.Booking{ID: store.NewID(), State: store.StatePending, Start: g.start}); err != nil {
		t.Fatal(err)
	}
	bookings, err := a.Bookings()
	if err != nil || bookings[0].State != "failed" || !strings.HasPrefix(bookings[0].Outcome, "Missed") {
		t.Errorf("bookings = %+v, %v", bookings, err)
	}
}

func TestRemembersClubPerGym(t *testing.T) {
	a, g, _, s, _ := setup(t)
	if err := a.RememberClub(3); err != nil {
		t.Fatal(err)
	}
	if err := a.SetWindowHours(24); err != nil {
		t.Fatal(err)
	}
	if session, err := New(s, a.scheduler).Resume(); err != nil || session.LastClubID != 3 {
		t.Errorf("after restarting: %+v, %v", session, err)
	}
	other := httptest.NewServer(g)
	defer other.Close()
	if session, err := a.SignIn(other.URL, "me", "secret"); err != nil || session.LastClubID != 0 {
		t.Errorf("at another gym: %+v, %v", session, err)
	}
}
