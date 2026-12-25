package awake

import (
	"os"
	"os/exec"
	"strconv"
)

// Keep stops the Mac from idling to sleep until the returned function is
// called or this process ends.
func Keep() (release func()) {
	cmd := exec.Command("/usr/bin/caffeinate", "-i", "-w", strconv.Itoa(os.Getpid()))
	if cmd.Start() != nil {
		return func() {}
	}
	return func() {
		_ = cmd.Process.Kill()
		_ = cmd.Wait()
	}
}
