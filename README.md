# PerfectGym Scheduler

A Windows, macOS and Linux app for browsing and booking classes at gyms which use PerfectGym. Classes which can't be booked yet can be scheduled, and are booked as soon as booking opens.

Download it from the [latest release](https://github.com/dekelpilli/perfectgym-scheduler/releases/tag/latest):

- **Windows:** `perfectgym-scheduler.exe`
- **macOS:** `perfectgym-scheduler-macos.zip`. Unzip it and move the app to Applications. The app isn't notarised, so the first time you open it, allow it under System Settings > Privacy & Security.
- **Linux (x86-64):** `perfectgym-scheduler-linux.tar.gz`. Needs GTK 3, WebKitGTK 4.1, systemd, and a keyring such as GNOME Keyring or KWallet.

## Scheduled bookings

The app can be closed while bookings are pending, as the operating system starts them. You need to stay signed in to the computer.

| | Windows | macOS | Linux |
|---|---|---|---|
| Runs through | Task Scheduler | A `launchd` user agent | A systemd user timer |
| Asleep when booking opens | Wakes the PC | Tries when the Mac next wakes | Tries when the computer next wakes |
| Off or signed out | Tries once you're back | Tries when you next log in | Tries when you next log in |

If you move the app, open it once so that pending bookings use its new location.

Booking is expected to open 46 hours before a class; change this in Settings if your gym differs. Class times are read in the computer's time zone.

Settings and booking logs are stored in `%APPDATA%\perfectgym-scheduler`, `~/Library/Application Support/perfectgym-scheduler` or `~/.config/perfectgym-scheduler`, and your password in the system keyring.

## Development

Requires Go and Node.js. On Linux, also install the GTK 3 and WebKitGTK 4.1 development packages, and add `-tags webkit2_41` to the Wails commands.

```sh
go test ./internal/...
go run github.com/wailsapp/wails/v2/cmd/wails@v2.17.4 dev
go run github.com/wailsapp/wails/v2/cmd/wails@v2.17.4 build -platform windows/amd64
go run github.com/wailsapp/wails/v2/cmd/wails@v2.17.4 build -platform darwin/universal
```

Pushing to `master` builds all three apps and replaces the `latest` release.
