package scheduler

import (
	"encoding/binary"
	"encoding/xml"
	"errors"
	"os"
	"os/user"
	"time"
	"unicode/utf16"
)

// windowsScheduler uses Windows Task Scheduler.
type windowsScheduler struct {
	executable string
}

func (windowsScheduler) Requirement() string {
	return "Leave this PC on or asleep, and stay signed in to Windows."
}

func (s windowsScheduler) Schedule(task Task) error {
	current, err := user.Current()
	if err != nil {
		return err
	}
	content, err := taskDefinition(task, current.Username, s.executable)
	if err != nil {
		return err
	}
	file, err := os.CreateTemp("", "perfectgym-*.xml")
	if err != nil {
		return err
	}
	defer os.Remove(file.Name())
	_, err = file.Write(content)
	if err = errors.Join(err, file.Close()); err != nil {
		return err
	}
	return schtasks("/create", "/f", "/tn", taskName(task.BookingID), "/xml", file.Name())
}

func (windowsScheduler) Remove(bookingID string) error {
	name := taskName(bookingID)
	if schtasks("/query", "/tn", name) != nil {
		return nil
	}
	return schtasks("/delete", "/f", "/tn", name)
}

func taskName(bookingID string) string { return "PerfectGym booking " + bookingID }

func schtasks(args ...string) error {
	return run("schtasks", args...)
}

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
		MultipleInstancesPolicy string
		// Windows treats the battery settings as true if they are missing.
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

// taskDefinition renders a Task Scheduler 1.2 document. Its boundaries are in
// UTC, so that they still hold if the computer changes time zone.
func taskDefinition(task Task, userID, executable string) ([]byte, error) {
	var t taskXML
	t.Version = "1.2"
	t.Namespace = "http://schemas.microsoft.com/windows/2004/02/mit/task"
	t.Description = "Books a gym class when booking opens."
	t.Trigger.StartBoundary = task.RunAt.UTC().Format(time.RFC3339)
	t.Trigger.EndBoundary = task.Expires.UTC().Format(time.RFC3339)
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
	t.Actions.Exec.Arguments = "--" + BookFlag + " " + task.BookingID

	body, err := xml.MarshalIndent(t, "", "  ")
	if err != nil {
		return nil, err
	}
	return utf16WithBOM(`<?xml version="1.0" encoding="UTF-16"?>` + "\n" + string(body)), nil
}

func utf16WithBOM(s string) []byte {
	out, _ := binary.Append(nil, binary.LittleEndian, utf16.Encode([]rune("\uFEFF"+s)))
	return out
}
