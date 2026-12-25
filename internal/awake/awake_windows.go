package awake

import (
	"runtime"

	"golang.org/x/sys/windows"
)

const (
	esContinuous     = 0x80000000
	esSystemRequired = 0x00000001
)

// Keep stops Windows from sleeping until the returned function is called.
// Without it, a PC woken by a task goes back to sleep within minutes.
func Keep() (release func()) {
	setState := windows.NewLazySystemDLL("kernel32.dll").NewProc("SetThreadExecutionState")
	// The state belongs to the calling thread.
	runtime.LockOSThread()
	_, _, _ = setState.Call(esContinuous | esSystemRequired)
	return func() {
		_, _, _ = setState.Call(esContinuous)
		runtime.UnlockOSThread()
	}
}
