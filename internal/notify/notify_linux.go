package notify

import "github.com/godbus/dbus/v5"

// Show displays a desktop notification.
func Show(title, body string) error {
	conn, err := dbus.ConnectSessionBus()
	if err != nil {
		return err
	}
	defer conn.Close()
	return conn.Object("org.freedesktop.Notifications", "/org/freedesktop/Notifications").Call(
		"org.freedesktop.Notifications.Notify", 0,
		"PerfectGym Scheduler", uint32(0), "", title, body,
		[]string{}, map[string]dbus.Variant{}, int32(-1),
	).Err
}
