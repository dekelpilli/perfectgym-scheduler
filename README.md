# PerfectGym Scheduler

A Windows app for browsing and booking classes at gyms which use PerfectGym. Classes which can't be booked yet can be scheduled, and are booked as soon as booking opens.

Download `perfectgym-scheduler.exe` from the [latest release](https://github.com/dekelpilli/perfectgym-scheduler/releases/tag/latest).

## Scheduled bookings

Each scheduled booking is a Windows Task Scheduler task, so the app can be closed. The PC must be on or asleep, with you signed in to Windows. If you move the `.exe`, open it once so that pending bookings use its new location.

Booking is expected to open 46 hours before a class; change this in Settings if your gym differs. Class times are read in the PC's time zone.

Settings and booking logs are stored in `%APPDATA%\perfectgym-scheduler`, and your password in Windows Credential Manager.

## Development

Requires Go and Node.js. Everything except background booking also works on macOS.

```sh
go test ./internal/...
go run github.com/wailsapp/wails/v2/cmd/wails@v2.17.4 dev
go run github.com/wailsapp/wails/v2/cmd/wails@v2.17.4 build -platform windows/amd64
```

Pushing to `master` builds the `.exe` and replaces the `latest` release.
