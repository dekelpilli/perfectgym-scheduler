package scheduler

import (
	"strings"
	"testing"
	"time"
)

func TestAgentDefinition(t *testing.T) {
	content, err := agentDefinition(Task{
		BookingID: "0123456789abcdef",
		RunAt:     time.Date(2026, 3, 4, 7, 58, 0, 0, time.Local),
	}, "/Applications/Gym & Co.app/Contents/MacOS/perfectgym-scheduler")
	if err != nil {
		t.Fatal(err)
	}
	compact := strings.Join(strings.Fields(string(content)), "")
	for _, want := range []string{
		"<key>Month</key><integer>3</integer><key>Day</key><integer>4</integer>",
		"<key>Hour</key><integer>7</integer><key>Minute</key><integer>58</integer>",
		"<string>/Applications/Gym&amp;Co.app/Contents/MacOS/perfectgym-scheduler</string><string>--book</string><string>0123456789abcdef</string>",
	} {
		if !strings.Contains(compact, want) {
			t.Errorf("missing %s in:\n%s", want, content)
		}
	}
}

func TestRefusesTemporaryDownloadPath(t *testing.T) {
	s := macScheduler{executable: "/private/var/folders/x/AppTranslocation/y/app", agentsDir: t.TempDir()}
	if err := s.Schedule(Task{BookingID: "0123456789abcdef"}); err == nil {
		t.Error("scheduled a path which won't exist later")
	}
}
