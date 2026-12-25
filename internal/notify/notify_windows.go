package notify

import (
	"errors"

	toast "git.sr.ht/~jackmordaunt/go-toast/v2"
)

const appID = "PerfectGym Scheduler"

// Show displays a Windows notification.
func Show(title, body string) error {
	// Windows can drop notifications from apps it has no registration for.
	registration := toast.SetAppData(toast.AppData{
		AppID: appID,
		GUID:  "{6D0B5C5E-3B0C-4E0B-9A53-0B6B3F7C2E41}",
	})
	n := toast.Notification{AppID: appID, Title: title, Body: body}
	return errors.Join(registration, n.Push())
}
