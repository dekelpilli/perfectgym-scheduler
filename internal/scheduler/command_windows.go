package scheduler

import (
	"os/exec"
	"syscall"
)

// command prepares a command which runs without flashing up a console window.
func command(name string, args ...string) *exec.Cmd {
	cmd := exec.Command(name, args...)
	cmd.SysProcAttr = &syscall.SysProcAttr{HideWindow: true}
	return cmd
}
