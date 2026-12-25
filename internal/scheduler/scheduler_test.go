package scheduler

import (
	"encoding/binary"
	"encoding/xml"
	"strings"
	"testing"
	"time"
	"unicode/utf16"
)

func TestDefinition(t *testing.T) {
	content, err := definition(Task{
		BookingID: "0123456789abcdef",
		RunAt:     time.Date(2026, 3, 4, 7, 58, 0, 0, time.Local),
		Expires:   time.Date(2026, 3, 6, 6, 0, 0, 0, time.Local),
	}, `PC\Me & Co`, `C:\My Apps\perfectgym-scheduler.exe`)
	if err != nil {
		t.Fatal(err)
	}
	if content[0] != 0xFF || content[1] != 0xFE {
		t.Fatal("missing UTF-16 LE byte order mark")
	}
	units := make([]uint16, len(content)/2-1)
	for i := range units {
		units[i] = binary.LittleEndian.Uint16(content[2+2*i:])
	}
	text := string(utf16.Decode(units))
	for _, want := range []string{
		"<StartBoundary>2026-03-04T07:58:00</StartBoundary>",
		"<EndBoundary>2026-03-06T06:00:00</EndBoundary>",
		"<StartWhenAvailable>true</StartWhenAvailable>",
		"<WakeToRun>true</WakeToRun>",
		`<UserId>PC\Me &amp; Co</UserId>`,
		`<Command>C:\My Apps\perfectgym-scheduler.exe</Command>`,
		"<Arguments>--book 0123456789abcdef</Arguments>",
	} {
		if !strings.Contains(text, want) {
			t.Errorf("missing %s in:\n%s", want, text)
		}
	}
	_, body, _ := strings.Cut(text, "?>")
	if err := xml.Unmarshal([]byte(body), new(struct{})); err != nil {
		t.Error(err)
	}
	if testing.Verbose() {
		t.Log(text)
	}
}
