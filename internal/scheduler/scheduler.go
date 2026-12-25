// Package scheduler registers operating system tasks which run a booking in
// the background.
package scheduler

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"time"
)

// BookFlag is the command-line flag which runs a booking.
const BookFlag = "book"

type Task struct {
	BookingID string
	RunAt     time.Time
	// Expires is when the task stops being useful.
	Expires time.Time
}

// Scheduler arranges for this executable to be run with "--book <id>". It may
// also run early, such as when the user signs in, and must then be left alone.
type Scheduler interface {
	// Schedule creates the booking's task, replacing any existing one.
	Schedule(Task) error
	// Remove deletes the booking's task, if it exists. On some systems this
	// ends the task's process, so a task must remove itself last.
	Remove(bookingID string) error
	// Requirement tells the user what a scheduled booking needs to run.
	Requirement() string
}

// New returns the scheduler for the current operating system.
func New() (Scheduler, error) {
	executable, err := os.Executable()
	if err != nil {
		return nil, err
	}
	switch runtime.GOOS {
	case "windows":
		return windowsScheduler{executable: executable}, nil
	case "darwin":
		home, err := os.UserHomeDir()
		if err != nil {
			return nil, err
		}
		return macScheduler{
			executable: executable,
			agentsDir:  filepath.Join(home, "Library", "LaunchAgents"),
		}, nil
	case "linux":
		config, err := os.UserConfigDir()
		if err != nil {
			return nil, err
		}
		return linuxScheduler{executable: executable, configDir: config}, nil
	}
	return nil, errors.New("only Windows, macOS and Linux are supported")
}

// run executes a scheduling command, including its output in any error.
func run(name string, args ...string) error {
	output, err := command(name, args...).CombinedOutput()
	if err != nil {
		return fmt.Errorf("%s failed: %w: %s", filepath.Base(name), err, strings.TrimSpace(string(output)))
	}
	return nil
}
