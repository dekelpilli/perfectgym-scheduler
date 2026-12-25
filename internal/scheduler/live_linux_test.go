package scheduler

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

func TestSystemdRunsAndRemovesTimer(t *testing.T) {
	if err := systemctl("list-timers"); err != nil {
		if os.Getenv("CI") != "" {
			t.Fatal(err)
		}
		t.Skip("no systemd user session: ", err)
	}
	dir := filepath.Join(t.TempDir(), `100% "$gym"=1`)
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	ran := filepath.Join(dir, "ran")
	script := filepath.Join(dir, "book.sh")
	if err := os.WriteFile(script, []byte("#!/bin/sh\necho \"$@\" \"$XDG_CONFIG_HOME\" >> \"$(dirname \"$0\")/ran\"\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	// systemd doesn't look for units here by itself.
	config := t.TempDir()
	t.Setenv("XDG_CONFIG_HOME", config)
	real, err := New()
	if err != nil {
		t.Fatal(err)
	}
	s := real.(linuxScheduler)
	s.executable = script
	const id = "00000000000000ff"
	t.Cleanup(func() { _ = s.Remove(id) })
	for _, delay := range []time.Duration{24 * time.Hour, 3 * time.Second} {
		if err := s.Schedule(Task{BookingID: id, RunAt: time.Now().Add(delay)}); err != nil {
			t.Fatal(err)
		}
	}
	var got []byte
	for deadline := time.Now().Add(15 * time.Second); len(got) == 0 && time.Now().Before(deadline); {
		time.Sleep(100 * time.Millisecond)
		got, _ = os.ReadFile(ran)
	}
	if !strings.HasPrefix(string(got), "--book "+id+" "+config+"\n") {
		t.Errorf("timer ran with %q", got)
	}
	for range 2 {
		if err := s.Remove(id); err != nil {
			t.Fatal(err)
		}
	}
	if systemctl("cat", unitName(id, "timer")) == nil {
		t.Error("timer still exists after removing it")
	}
}
