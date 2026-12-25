// Package scheduler registers operating system tasks which run a booking in
// the background.
package scheduler

import (
	"bytes"
	"encoding/binary"
	"encoding/xml"
	"time"
	"unicode/utf16"
)

type Task struct {
	BookingID string
	RunAt     time.Time
	// Expires is when the task stops being useful.
	Expires time.Time
}

type Scheduler interface {
	// Active reports whether tasks will actually run on this system.
	Active() bool
	// Schedule creates the booking's task, replacing any existing one.
	Schedule(Task) error
	Cancel(bookingID string) error
}

func taskName(bookingID string) string { return "PerfectGym booking " + bookingID }

type taskXML struct {
	XMLName     xml.Name `xml:"Task"`
	Version     string   `xml:"version,attr"`
	Namespace   string   `xml:"xmlns,attr"`
	Description string   `xml:"RegistrationInfo>Description"`
	Trigger     struct {
		StartBoundary string
		EndBoundary   string
		Enabled       bool
	} `xml:"Triggers>TimeTrigger"`
	Principal struct {
		ID        string `xml:"id,attr"`
		UserID    string `xml:"UserId"`
		LogonType string
		RunLevel  string
	} `xml:"Principals>Principal"`
	Settings struct {
		MultipleInstancesPolicy    string
		DisallowStartIfOnBatteries bool
		StopIfGoingOnBatteries     bool
		StartWhenAvailable         bool
		RunOnlyIfNetworkAvailable  bool
		WakeToRun                  bool
		ExecutionTimeLimit         string
		DeleteExpiredTaskAfter     string
	}
	Actions struct {
		Context string `xml:"Context,attr"`
		Exec    struct {
			Command   string
			Arguments string
		}
	}
}

// definition renders a Task Scheduler 1.2 document. Its boundaries have no
// offset, so Windows reads them as local time.
func definition(task Task, userID, executable string) ([]byte, error) {
	const layout = "2006-01-02T15:04:05"
	var t taskXML
	t.Version = "1.2"
	t.Namespace = "http://schemas.microsoft.com/windows/2004/02/mit/task"
	t.Description = "Books a gym class when booking opens."
	t.Trigger.StartBoundary = task.RunAt.Local().Format(layout)
	t.Trigger.EndBoundary = task.Expires.Local().Format(layout)
	t.Trigger.Enabled = true
	t.Principal.ID = "Author"
	t.Principal.UserID = userID
	t.Principal.LogonType = "InteractiveToken"
	t.Principal.RunLevel = "LeastPrivilege"
	t.Settings.MultipleInstancesPolicy = "IgnoreNew"
	t.Settings.StartWhenAvailable = true
	t.Settings.WakeToRun = true
	t.Settings.ExecutionTimeLimit = "PT1H"
	t.Settings.DeleteExpiredTaskAfter = "PT1H"
	t.Actions.Context = "Author"
	t.Actions.Exec.Command = executable
	t.Actions.Exec.Arguments = "--book " + task.BookingID

	body, err := xml.MarshalIndent(t, "", "  ")
	if err != nil {
		return nil, err
	}
	return utf16WithBOM(`<?xml version="1.0" encoding="UTF-16"?>` + "\n" + string(body)), nil
}

func utf16WithBOM(s string) []byte {
	var out bytes.Buffer
	_ = binary.Write(&out, binary.LittleEndian, append([]uint16{0xFEFF}, utf16.Encode([]rune(s))...))
	return out.Bytes()
}
