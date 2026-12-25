package awake

import (
	"syscall"

	"github.com/godbus/dbus/v5"
)

// Keep stops the computer from idling to sleep until the returned function is
// called. logind holds the lock until its file descriptor is closed.
func Keep() (release func()) {
	conn, err := dbus.ConnectSystemBus()
	if err != nil {
		return func() {}
	}
	defer conn.Close()
	var lock dbus.UnixFD
	err = conn.Object("org.freedesktop.login1", "/org/freedesktop/login1").Call(
		"org.freedesktop.login1.Manager.Inhibit", 0,
		"idle", "PerfectGym Scheduler", "Booking a class", "block",
	).Store(&lock)
	if err != nil {
		return func() {}
	}
	return func() { _ = syscall.Close(int(lock)) }
}
