package notify

import "os/exec"

// Show displays a macOS notification.
func Show(title, body string) error {
	return exec.Command("/usr/bin/osascript",
		"-e", "on run argv",
		"-e", "display notification (item 2 of argv) with title (item 1 of argv)",
		"-e", "end run",
		title, body).Run()
}
