package scheduler

import (
	"testing"
	"time"
)

func TestTaskSchedulerAcceptsAndRemovesTask(t *testing.T) {
	s, err := New()
	if err != nil {
		t.Fatal(err)
	}
	const id = "00000000000000ff"
	task := Task{BookingID: id, RunAt: time.Now().Add(24 * time.Hour), Expires: time.Now().Add(48 * time.Hour)}
	t.Cleanup(func() { _ = s.Remove(id) })
	for range 2 {
		if err := s.Schedule(task); err != nil {
			t.Fatal(err)
		}
	}
	if err := schtasks("/query", "/tn", taskName(id)); err != nil {
		t.Fatal(err)
	}
	for range 2 {
		if err := s.Remove(id); err != nil {
			t.Fatal(err)
		}
	}
	if schtasks("/query", "/tn", taskName(id)) == nil {
		t.Error("task still exists after removing it")
	}
}
