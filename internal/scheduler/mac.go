package scheduler

import (
	"bytes"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"text/template"
	"time"
)

// macScheduler uses launchd, with one user agent per booking.
type macScheduler struct {
	executable string
	agentsDir  string
}

func (macScheduler) Requirement() string {
	return "Keep this Mac awake and stay logged in. If it's asleep when booking opens, the app tries as soon as it wakes."
}

func (s macScheduler) Schedule(task Task) error {
	// macOS runs apps opened straight from a download from a temporary path.
	if strings.Contains(s.executable, "/AppTranslocation/") {
		return errors.New("move the app to your Applications folder and reopen it before scheduling")
	}
	content, err := agentDefinition(task, s.executable)
	if err != nil {
		return err
	}
	if err := s.Remove(task.BookingID); err != nil {
		return err
	}
	if err := os.MkdirAll(s.agentsDir, 0o755); err != nil {
		return err
	}
	path := s.agentPath(task.BookingID)
	if err := os.WriteFile(path, content, 0o644); err != nil {
		return err
	}
	// launchd can take a moment to finish removing the previous agent.
	for attempt := 0; ; attempt++ {
		if err = launchctl("bootstrap", domain(), path); err == nil {
			return nil
		}
		if attempt == 9 {
			return errors.Join(err, os.Remove(path))
		}
		time.Sleep(200 * time.Millisecond)
	}
}

// Remove deletes the file first, as launchd ends the agent's own process.
func (s macScheduler) Remove(bookingID string) error {
	err := os.Remove(s.agentPath(bookingID))
	if err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	service := domain() + "/" + agentLabel(bookingID)
	if launchctl("print", service) != nil {
		return nil
	}
	return launchctl("bootout", service)
}

func (s macScheduler) agentPath(bookingID string) string {
	return filepath.Join(s.agentsDir, agentLabel(bookingID)+".plist")
}

func agentLabel(bookingID string) string { return "perfectgym-scheduler." + bookingID }

// domain is the user's graphical login session.
func domain() string { return fmt.Sprintf("gui/%d", os.Getuid()) }

func launchctl(args ...string) error {
	return run("/bin/launchctl", args...)
}

// RunAtLoad covers a booking missed while logged out, by also running the
// agent at login. The calendar has no year, but a finished agent is removed.
var agentTemplate = template.Must(template.New("agent").Parse(`<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>Label</key>
	<string>{{html .Label}}</string>
	<key>ProgramArguments</key>
	<array>
		<string>{{html .Executable}}</string>
		<string>--{{.Flag}}</string>
		<string>{{html .BookingID}}</string>
	</array>
	<key>RunAtLoad</key>
	<true/>
	<key>ProcessType</key>
	<string>Interactive</string>
	<key>StartCalendarInterval</key>
	<dict>
		<key>Month</key>
		<integer>{{printf "%d" .RunAt.Month}}</integer>
		<key>Day</key>
		<integer>{{.RunAt.Day}}</integer>
		<key>Hour</key>
		<integer>{{.RunAt.Hour}}</integer>
		<key>Minute</key>
		<integer>{{.RunAt.Minute}}</integer>
	</dict>
</dict>
</plist>
`))

func agentDefinition(task Task, executable string) ([]byte, error) {
	var out bytes.Buffer
	err := agentTemplate.Execute(&out, struct {
		Label, Executable, Flag, BookingID string
		RunAt                              time.Time
	}{agentLabel(task.BookingID), executable, BookFlag, task.BookingID, task.RunAt.Local()})
	return out.Bytes(), err
}
