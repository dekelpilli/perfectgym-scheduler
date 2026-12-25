package scheduler

import (
	"os"
	"path/filepath"
	"testing"
	"time"
)

func TestLaunchdRunsAndRemovesAgent(t *testing.T) {
	dir := t.TempDir()
	ran := filepath.Join(dir, "ran")
	script := filepath.Join(dir, "book.sh")
	if err := os.WriteFile(script, []byte("#!/bin/sh\necho \"$@\" > '"+ran+"'\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	const id = "00000000000000ff"
	s := macScheduler{executable: script, agentsDir: filepath.Join(dir, "agents")}
	t.Cleanup(func() { _ = s.Remove(id) })
	for range 2 {
		if err := s.Schedule(Task{BookingID: id, RunAt: time.Now().Add(24 * time.Hour)}); err != nil {
			t.Fatal(err)
		}
	}
	var got []byte
	for deadline := time.Now().Add(15 * time.Second); len(got) == 0 && time.Now().Before(deadline); {
		time.Sleep(100 * time.Millisecond)
		got, _ = os.ReadFile(ran)
	}
	if string(got) != "--book "+id+"\n" {
		t.Errorf("agent ran with %q", got)
	}
	for range 2 {
		if err := s.Remove(id); err != nil {
			t.Fatal(err)
		}
	}
	if _, err := os.Stat(s.agentPath(id)); !os.IsNotExist(err) {
		t.Errorf("agent file still exists: %v", err)
	}
}
