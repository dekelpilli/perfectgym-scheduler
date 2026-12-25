package scheduler

import (
	"errors"
	"fmt"
	"os"
	"os/exec"
	"os/user"
	"strings"
	"syscall"
)

type windowsScheduler struct{}

func New() Scheduler { return windowsScheduler{} }

func (windowsScheduler) Active() bool { return true }

func (windowsScheduler) Schedule(task Task) error {
	current, err := user.Current()
	if err != nil {
		return err
	}
	executable, err := os.Executable()
	if err != nil {
		return err
	}
	content, err := definition(task, current.Username, executable)
	if err != nil {
		return err
	}
	file, err := os.CreateTemp("", "perfectgym-*.xml")
	if err != nil {
		return err
	}
	defer os.Remove(file.Name())
	_, err = file.Write(content)
	if err = errors.Join(err, file.Close()); err != nil {
		return err
	}
	return schtasks("/create", "/f", "/tn", taskName(task.BookingID), "/xml", file.Name())
}

func (windowsScheduler) Cancel(bookingID string) error {
	name := taskName(bookingID)
	if schtasks("/query", "/tn", name) != nil {
		return nil
	}
	return schtasks("/delete", "/f", "/tn", name)
}

func schtasks(args ...string) error {
	cmd := exec.Command("schtasks", args...)
	cmd.SysProcAttr = &syscall.SysProcAttr{HideWindow: true}
	output, err := cmd.CombinedOutput()
	if err != nil {
		return fmt.Errorf("Windows Task Scheduler refused the request: %s", strings.TrimSpace(string(output)))
	}
	return nil
}
