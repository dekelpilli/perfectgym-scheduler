// Package booking decides what can be done with a class, and books it when its
// booking window opens.
package booking

import (
	"context"
	"errors"
	"fmt"
	"time"

	"perfectgym-scheduler/internal/perfectgym"
	"perfectgym-scheduler/internal/store"
)

// Action is what the user can currently do with a class, or why they can't.
type Action string

const (
	ActionBook         Action = "book"
	ActionJoinWaitlist Action = "waitlist"
	ActionSchedule     Action = "schedule"
	ActionBooked       Action = "booked"
	ActionWaitlisted   Action = "waitlisted"
	ActionStarted      Action = "started"
	ActionNone         Action = "none"
)

// Decide returns the action for a class. ActionNone comes with a reason.
func Decide(class perfectgym.Class, started bool) (Action, string) {
	switch class.Status {
	case perfectgym.StatusBooked:
		return ActionBooked, ""
	case perfectgym.StatusAwaiting:
		return ActionWaitlisted, ""
	}
	if started {
		return ActionStarted, ""
	}
	switch class.Status {
	case perfectgym.StatusBookable:
		return ActionBook, ""
	case perfectgym.StatusAwaitable:
		return ActionJoinWaitlist, ""
	case perfectgym.StatusFullBooked:
		return ActionNone, "Full"
	case perfectgym.StatusUnavailable:
		if class.StatusReason == perfectgym.ReasonTooSoon {
			return ActionSchedule, ""
		}
	}
	if class.StatusReason != "" {
		return ActionNone, class.StatusReason
	}
	return ActionNone, "Unavailable"
}

// OpensAt returns when booking opens, by wall clock.
func OpensAt(start time.Time, windowHours int) time.Time {
	return time.Date(start.Year(), start.Month(), start.Day(), start.Hour()-windowHours,
		start.Minute(), start.Second(), 0, start.Location())
}

const (
	// LeadTime is how long before opening a scheduled booking starts.
	LeadTime = 2 * time.Minute
	// giveUpAfter bounds the attempt, from the latest of opening, starting and
	// waking from sleep.
	giveUpAfter = 15 * time.Minute
	// sleptAfter is longer than one check can take while the computer is awake.
	sleptAfter = 5 * time.Minute

	maxLoginRejections = 3
	maxBookAttempts    = 10
)

type API interface {
	Class(ctx context.Context, clubID int, date string, classID int) (perfectgym.Class, error)
	Book(ctx context.Context, clubID, classID int) error
}

type Clock interface {
	Now() time.Time
	Sleep(time.Duration)
}

type SystemClock struct{}

func (SystemClock) Now() time.Time        { return time.Now() }
func (SystemClock) Sleep(d time.Duration) { time.Sleep(d) }

// Run waits for the window to open and books the class. It returns the final
// state and a sentence describing it.
func Run(ctx context.Context, api API, clock Clock, b store.Booking, log func(string)) (store.State, string) {
	// Rounding drops the monotonic reading, which can stop during sleep.
	now := func() time.Time { return clock.Now().Round(0) }
	giveUpFrom := func(t time.Time) time.Time {
		if deadline := t.Add(giveUpAfter); deadline.Before(b.Start) {
			return deadline
		}
		return b.Start
	}
	lastCheck := now()
	deadline := giveUpFrom(lastCheck)
	if b.OpensAt.After(lastCheck) {
		deadline = giveUpFrom(b.OpensAt)
	}

	var loginRejections, bookAttempts int
	lastProblem := "Booking never opened."
	for {
		checkedAt := now()
		if checkedAt.Sub(lastCheck) > sleptAfter && checkedAt.After(b.OpensAt) {
			log("Carrying on after the computer was asleep.")
			deadline = giveUpFrom(checkedAt)
		}
		if !checkedAt.Before(deadline) {
			break
		}
		lastCheck = checkedAt
		class, err := api.Class(ctx, b.ClubID, b.Date(), b.ClassID)
		if err == nil {
			action, reason := Decide(class, false)
			switch {
			case action == ActionBooked:
				return store.StateBooked, "Booked."
			case action == ActionWaitlisted:
				return store.StateWaitlisted, "You're on the waitlist."
			case action == ActionSchedule:
				log("Waiting for booking to open.")
			case action == ActionJoinWaitlist && !b.JoinWaitlist:
				return store.StateFailed, "Only waitlist places were left."
			case action == ActionNone:
				return store.StateFailed, fmt.Sprintf("Could not be booked: %s.", reason)
			case bookAttempts == maxBookAttempts:
				return store.StateFailed, "The gym kept refusing the booking. " + lastProblem
			default:
				bookAttempts++
				if err = api.Book(ctx, b.ClubID, b.ClassID); err == nil {
					if action == ActionJoinWaitlist {
						return store.StateWaitlisted, "Class was full, so you've joined the waitlist."
					}
					return store.StateBooked, "Booked."
				}
			}
		}
		if err != nil {
			if errors.Is(err, perfectgym.ErrClassNotFound) {
				return store.StateFailed, "The class was removed from the timetable."
			}
			if errors.Is(err, perfectgym.ErrLoginRejected) {
				if loginRejections++; loginRejections == maxLoginRejections {
					return store.StateFailed, "The gym rejected your login. Sign in again."
				}
			}
			lastProblem = fmt.Sprintf("Last problem: %v.", err)
			log(fmt.Sprintf("Will retry: %v.", err))
		}
		clock.Sleep(pollDelay(clock.Now(), b.OpensAt))
	}
	return store.StateFailed, "Gave up waiting. " + lastProblem
}

// pollDelay checks most often just after the expected opening time.
func pollDelay(now, opensAt time.Time) time.Duration {
	const earlyBy = 2 * time.Second
	untilOpen := opensAt.Sub(now)
	switch {
	case untilOpen > earlyBy:
		return min(untilOpen-earlyBy, 30*time.Second)
	case untilOpen > -time.Minute:
		return 2 * time.Second
	case untilOpen > -5*time.Minute:
		return 5 * time.Second
	default:
		return 15 * time.Second
	}
}
