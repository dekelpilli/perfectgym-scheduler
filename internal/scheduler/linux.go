package scheduler

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"time"
)

// linuxScheduler uses systemd user timers.
type linuxScheduler struct {
	executable string
	configDir  string
}

func (linuxScheduler) Requirement() string {
	return "Keep this computer awake and stay logged in. If it's asleep when booking opens, the app tries as soon as it wakes."
}

func (s linuxScheduler) Schedule(task Task) error {
	if err := systemctl("list-timers"); err != nil {
		return fmt.Errorf("scheduling needs a Linux system which uses systemd: %w", err)
	}
	if err := s.install(task); err != nil {
		return errors.Join(err, s.Remove(task.BookingID))
	}
	return nil
}

func (s linuxScheduler) install(task Task) error {
	if err := os.MkdirAll(s.unitsDir(), 0o755); err != nil {
		return err
	}
	service, timer := unitDefinitions(task, s.executable, s.configDir)
	servicePath, timerPath := s.unitPath(task.BookingID, "service"), s.unitPath(task.BookingID, "timer")
	if err := os.WriteFile(servicePath, []byte(service), 0o644); err != nil {
		return err
	}
	if err := os.WriteFile(timerPath, []byte(timer), 0o644); err != nil {
		return err
	}
	if err := systemctl("daemon-reload"); err != nil {
		return err
	}
	// Full paths let systemd find the units if only the user's shell relocates
	// their config directory.
	if err := systemctl("link", servicePath); err != nil {
		return err
	}
	if err := systemctl("enable", timerPath); err != nil {
		return err
	}
	return systemctl("restart", unitName(task.BookingID, "timer"))
}

// Remove leaves a running service alone, as only its timer is stopped.
func (s linuxScheduler) Remove(bookingID string) error {
	timer := s.unitPath(bookingID, "timer")
	if _, err := os.Stat(timer); errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	return errors.Join(
		systemctl("disable", "--now", unitName(bookingID, "timer")),
		systemctl("disable", unitName(bookingID, "service")),
		os.Remove(timer),
		os.Remove(s.unitPath(bookingID, "service")),
		systemctl("daemon-reload"),
	)
}

func (s linuxScheduler) unitsDir() string { return filepath.Join(s.configDir, "systemd", "user") }

func (s linuxScheduler) unitPath(bookingID, kind string) string {
	return filepath.Join(s.unitsDir(), unitName(bookingID, kind))
}

func unitName(bookingID, kind string) string {
	return "perfectgym-scheduler-" + bookingID + "." + kind
}

func systemctl(args ...string) error {
	return run("systemctl", append([]string{"--user"}, args...)...)
}

// unitDefinitions renders the service and its timer. OnStartupSec covers a
// booking missed while logged out, by also running the service at login. systemd
// restricts the characters in a program's path, but not in sh's arguments.
func unitDefinitions(task Task, executable, configDir string) (service, timer string) {
	quote := strings.NewReplacer(`\`, `\\`, `"`, `\"`, `%`, `%%`).Replace
	service = fmt.Sprintf(`[Unit]
Description=Book a gym class when booking opens

[Service]
Type=exec
Environment="XDG_CONFIG_HOME=%s"
ExecStart=/bin/sh -c 'exec "$$0" "$$@"' "%s" --%s %s
`, quote(configDir), strings.ReplaceAll(quote(executable), `$`, `$$`), BookFlag, task.BookingID)
	timer = fmt.Sprintf(`[Unit]
Description=Book a gym class when booking opens

[Timer]
OnCalendar=%s UTC
OnStartupSec=30
AccuracySec=1

[Install]
WantedBy=timers.target
`, task.RunAt.UTC().Format(time.DateTime))
	return service, timer
}
