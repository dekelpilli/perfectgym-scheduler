package booking

import (
	"context"
	"errors"
	"testing"
	"time"

	"perfectgym-scheduler/internal/perfectgym"
	"perfectgym-scheduler/internal/store"
)

func class(status, reason string) perfectgym.Class {
	return perfectgym.Class{Status: status, StatusReason: reason}
}

var tooSoon = class("Unavailable", "Too soon to book")

func TestDecide(t *testing.T) {
	for _, tc := range []struct {
		class  perfectgym.Class
		action Action
		reason string
	}{
		{class("Bookable", ""), ActionBook, ""},
		{class("Awaitable", ""), ActionJoinWaitlist, ""},
		{tooSoon, ActionSchedule, ""},
		{class("Unavailable", "Membership expired"), ActionNone, "Membership expired"},
		{class("Unavailable", ""), ActionNone, "Unavailable"},
		{class("Booked", ""), ActionBooked, ""},
		{class("Awaiting", ""), ActionWaitlisted, ""},
		{class("FullBooked", ""), ActionNone, "Full"},
		{class("SomethingNew", ""), ActionNone, "Unavailable"},
	} {
		action, reason := Decide(tc.class, false)
		if action != tc.action || reason != tc.reason {
			t.Errorf("Decide(%s, %s) = %s, %q", tc.class.Status, tc.class.StatusReason, action, reason)
		}
	}
}

func TestDecideOnceStarted(t *testing.T) {
	for status, want := range map[string]Action{
		"Bookable": ActionStarted, "FullBooked": ActionStarted, "Booked": ActionBooked, "Awaiting": ActionWaitlisted,
	} {
		if action, _ := Decide(class(status, ""), true); action != want {
			t.Errorf("Decide(%s) = %s, want %s", status, action, want)
		}
	}
}

func TestOpensAtUsesWallClockAcrossDaylightSaving(t *testing.T) {
	melbourne, err := time.LoadLocation("Australia/Melbourne")
	if err != nil {
		t.Fatal(err)
	}
	// Clocks went back on 5 April 2026.
	got := OpensAt(time.Date(2026, 4, 6, 6, 0, 0, 0, melbourne), 46)
	if want := time.Date(2026, 4, 4, 8, 0, 0, 0, melbourne); !got.Equal(want) {
		t.Errorf("got %v, want %v", got, want)
	}
}

type fakeClock struct {
	now time.Time
	// asleep is added to the next Sleep, as if the computer slept.
	asleep time.Duration
}

func (c *fakeClock) Now() time.Time { return c.now }
func (c *fakeClock) Sleep(d time.Duration) {
	c.now = c.now.Add(d + c.asleep)
	c.asleep = 0
}

func TestRunBooksAfterComputerSleeps(t *testing.T) {
	opens := time.Date(2026, 3, 14, 8, 0, 0, 0, time.UTC)
	clock := &fakeClock{now: opens.Add(-LeadTime), asleep: 3 * time.Hour}
	api := &fakeAPI{clock: clock, class: func(now time.Time) (perfectgym.Class, error) {
		if now.Before(opens) {
			return tooSoon, nil
		}
		return class("Bookable", ""), nil
	}}
	b := store.Booking{OpensAt: opens, Start: opens.Add(46 * time.Hour)}
	if state, outcome := Run(context.Background(), api, clock, b, func(string) {}); state != store.StateBooked {
		t.Errorf("got %s (%s)", state, outcome)
	}

	clock = &fakeClock{now: opens.Add(-LeadTime), asleep: 47 * time.Hour}
	api = &fakeAPI{clock: clock, class: api.class}
	if state, _ := Run(context.Background(), api, clock, b, func(string) {}); state != store.StateFailed || len(api.bookedAt) != 0 {
		t.Errorf("got %s with %d requests after the class started", state, len(api.bookedAt))
	}
}

type fakeAPI struct {
	clock    *fakeClock
	class    func(now time.Time) (perfectgym.Class, error)
	book     func() error
	bookedAt []time.Time
	lookups  int
}

func (f *fakeAPI) Class(context.Context, int, string, int) (perfectgym.Class, error) {
	f.lookups++
	return f.class(f.clock.now)
}

func (f *fakeAPI) Book(context.Context, int, int) error {
	f.bookedAt = append(f.bookedAt, f.clock.now)
	if f.book != nil {
		return f.book()
	}
	return nil
}

func TestRun(t *testing.T) {
	opens := time.Date(2026, 3, 14, 8, 0, 0, 0, time.UTC)
	always := func(c perfectgym.Class, err error) func(time.Time) (perfectgym.Class, error) {
		return func(time.Time) (perfectgym.Class, error) { return c, err }
	}
	opening := func(at time.Time, then perfectgym.Class) func(time.Time) (perfectgym.Class, error) {
		return func(now time.Time) (perfectgym.Class, error) {
			if now.Before(at) {
				return tooSoon, nil
			}
			return then, nil
		}
	}
	failures := 0
	attempts := 0
	for _, tc := range []struct {
		name       string
		class      func(time.Time) (perfectgym.Class, error)
		book       func() error
		noWaitlist bool
		state      store.State
		books      int
	}{
		{name: "books on opening", class: opening(opens, class("Bookable", "")), state: store.StateBooked, books: 1},
		{name: "opens late", class: opening(opens.Add(9*time.Minute), class("Bookable", "")), state: store.StateBooked, books: 1},
		{name: "never opens", class: always(tooSoon, nil), state: store.StateFailed},
		{name: "joins waitlist", class: always(class("Awaitable", ""), nil), state: store.StateWaitlisted, books: 1},
		{name: "declines waitlist", class: always(class("Awaitable", ""), nil), noWaitlist: true, state: store.StateFailed},
		{name: "full", class: always(class("FullBooked", ""), nil), state: store.StateFailed},
		{name: "already booked", class: always(class("Booked", ""), nil), state: store.StateBooked},
		{name: "already waiting", class: always(class("Awaiting", ""), nil), state: store.StateWaitlisted},
		{name: "removed", class: always(perfectgym.Class{}, perfectgym.ErrClassNotFound), state: store.StateFailed},
		{name: "login rejected", class: always(perfectgym.Class{}, perfectgym.ErrLoginRejected), state: store.StateFailed},
		{
			name: "recovers from errors",
			class: func(time.Time) (perfectgym.Class, error) {
				if failures++; failures < 5 {
					return perfectgym.Class{}, errors.New("timeout")
				}
				return class("Bookable", ""), nil
			},
			state: store.StateBooked, books: 1,
		},
		{
			name: "booked despite an error response",
			class: func(time.Time) (perfectgym.Class, error) {
				if attempts > 0 {
					return class("Booked", ""), nil
				}
				return class("Bookable", ""), nil
			},
			book:  func() error { attempts++; return errors.New("timeout") },
			state: store.StateBooked, books: 1,
		},
		{
			name:  "always refused",
			class: always(class("Bookable", ""), nil),
			book:  func() error { return &perfectgym.StatusError{Code: 499} },
			state: store.StateFailed, books: maxBookAttempts,
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			clock := &fakeClock{now: opens.Add(-LeadTime)}
			api := &fakeAPI{clock: clock, class: tc.class, book: tc.book}
			b := store.Booking{OpensAt: opens, Start: opens.Add(46 * time.Hour), JoinWaitlist: !tc.noWaitlist}
			state, outcome := Run(context.Background(), api, clock, b, func(string) {})
			if state != tc.state || outcome == "" {
				t.Errorf("got %s (%s), want %s", state, outcome, tc.state)
			}
			if len(api.bookedAt) != tc.books {
				t.Errorf("made %d booking requests, want %d", len(api.bookedAt), tc.books)
			}
			if clock.now.After(opens.Add(giveUpAfter + time.Minute)) {
				t.Errorf("still running at %v", clock.now)
			}
			if tc.name == "books on opening" && api.bookedAt[0].Sub(opens) > 2*time.Second {
				t.Errorf("booked %v after opening", api.bookedAt[0].Sub(opens))
			}
			if api.lookups > 150 {
				t.Errorf("made %d timetable requests", api.lookups)
			}
		})
	}
}
