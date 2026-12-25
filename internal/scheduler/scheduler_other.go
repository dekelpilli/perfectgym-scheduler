//go:build !windows

package scheduler

type inactive struct{}

// New returns a scheduler which accepts tasks but never runs them, for
// development away from Windows.
func New() Scheduler { return inactive{} }

func (inactive) Active() bool        { return false }
func (inactive) Schedule(Task) error { return nil }
func (inactive) Cancel(string) error { return nil }
