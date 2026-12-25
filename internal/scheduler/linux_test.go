package scheduler

import (
	"strings"
	"testing"
	"time"
)

func TestUnitDefinitions(t *testing.T) {
	service, timer := unitDefinitions(Task{
		BookingID: "0123456789abcdef",
		RunAt:     time.Date(2026, 3, 4, 7, 58, 0, 0, time.FixedZone("", 11*60*60)),
	}, `/home/me/100% "gym"=1/perfectgym-scheduler`, "/home/me/$config")
	if want := `Environment="XDG_CONFIG_HOME=/home/me/$config"`; !strings.Contains(service, want) {
		t.Errorf("missing %s in:\n%s", want, service)
	}
	if want := `ExecStart=/bin/sh -c 'exec "$$0" "$$@"' "/home/me/100%% \"gym\"=1/perfectgym-scheduler" --book 0123456789abcdef`; !strings.Contains(service, want) {
		t.Errorf("missing %s in:\n%s", want, service)
	}
	if want := "OnCalendar=2026-03-03 20:58:00 UTC\n"; !strings.Contains(timer, want) {
		t.Errorf("missing %s in:\n%s", want, timer)
	}
}
