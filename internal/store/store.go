// Package store persists settings and scheduled bookings as JSON files.
package store

import (
	"crypto/rand"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"time"
)

const DefaultWindowHours = 46

// Account identifies a login at a gym.
type Account struct {
	URL   string `json:"url"`
	Login string `json:"login"`
}

type Settings struct {
	Account
	WindowHours int `json:"windowHours"`
	// LastClubID is the last club viewed at this gym, or 0.
	LastClubID int `json:"lastClubId"`
}

type State string

const (
	StatePending    State = "pending"
	StateRunning    State = "running"
	StateBooked     State = "booked"
	StateWaitlisted State = "waitlisted"
	StateFailed     State = "failed"
	StateCancelled  State = "cancelled"
)

type LogEntry struct {
	Time    time.Time `json:"time"`
	Message string    `json:"message"`
}

// Booking is a request to book a class once its booking window opens.
type Booking struct {
	Account
	ID           string     `json:"id"`
	ClubID       int        `json:"clubId"`
	ClubName     string     `json:"clubName"`
	ClassID      int        `json:"classId"`
	ClassName    string     `json:"className"`
	Trainer      string     `json:"trainer"`
	Start        time.Time  `json:"start"`
	OpensAt      time.Time  `json:"opensAt"`
	JoinWaitlist bool       `json:"joinWaitlist"`
	State        State      `json:"state"`
	Outcome      string     `json:"outcome"`
	UpdatedAt    time.Time  `json:"updatedAt"`
	Log          []LogEntry `json:"log"`
}

// Date is the class's timetable date.
func (b Booking) Date() string { return b.Start.Format(time.DateOnly) }

type Store struct {
	dir string
}

// Default opens the store in the user's application data directory.
func Default() (*Store, error) {
	base, err := os.UserConfigDir()
	if err != nil {
		return nil, err
	}
	return New(filepath.Join(base, "perfectgym-scheduler"))
}

func New(dir string) (*Store, error) {
	if err := os.MkdirAll(filepath.Join(dir, "bookings"), 0o700); err != nil {
		return nil, err
	}
	return &Store{dir: dir}, nil
}

func (s *Store) settingsPath() string { return filepath.Join(s.dir, "settings.json") }

func (s *Store) Settings() (Settings, error) {
	var settings Settings
	err := readJSON(s.settingsPath(), &settings)
	if errors.Is(err, fs.ErrNotExist) {
		err = nil
	}
	if settings.WindowHours < 1 {
		settings.WindowHours = DefaultWindowHours
	}
	return settings, err
}

func (s *Store) SaveSettings(settings Settings) error {
	return writeJSON(s.settingsPath(), settings)
}

func NewID() string {
	b := make([]byte, 8)
	_, _ = rand.Read(b)
	return hex.EncodeToString(b)
}

var validID = regexp.MustCompile(`^[0-9a-f]{16}$`)

func (s *Store) bookingPath(id string) (string, error) {
	if !validID.MatchString(id) {
		return "", fmt.Errorf("invalid booking id %q", id)
	}
	return filepath.Join(s.dir, "bookings", id+".json"), nil
}

func (s *Store) Booking(id string) (Booking, error) {
	var b Booking
	path, err := s.bookingPath(id)
	if err != nil {
		return b, err
	}
	return b, readJSON(path, &b)
}

func (s *Store) SaveBooking(b Booking) error {
	path, err := s.bookingPath(b.ID)
	if err != nil {
		return err
	}
	b.UpdatedAt = time.Now()
	return writeJSON(path, b)
}

// Bookings returns every readable booking, along with any errors for the rest.
func (s *Store) Bookings() ([]Booking, error) {
	entries, err := os.ReadDir(filepath.Join(s.dir, "bookings"))
	if err != nil {
		return nil, err
	}
	var bookings []Booking
	var errs []error
	for _, entry := range entries {
		id, isJSON := strings.CutSuffix(entry.Name(), ".json")
		if !isJSON {
			continue
		}
		b, err := s.Booking(id)
		if err != nil {
			errs = append(errs, fmt.Errorf("%s: %w", entry.Name(), err))
			continue
		}
		bookings = append(bookings, b)
	}
	return bookings, errors.Join(errs...)
}

func readJSON(path string, out any) error {
	content, err := os.ReadFile(path)
	if err != nil {
		return err
	}
	return json.Unmarshal(content, out)
}

// writeJSON replaces the file atomically, as the app and a background booking
// can access the same file.
func writeJSON(path string, value any) error {
	content, err := json.MarshalIndent(value, "", "  ")
	if err != nil {
		return err
	}
	tmp, err := os.CreateTemp(filepath.Dir(path), "*.tmp")
	if err != nil {
		return err
	}
	defer os.Remove(tmp.Name())
	_, err = tmp.Write(content)
	// Syncing before the rename stops a power cut from leaving an empty file.
	if err = errors.Join(err, tmp.Sync(), tmp.Close()); err != nil {
		return err
	}
	// Windows refuses to replace a file while another process has it open.
	for attempt := 0; ; attempt++ {
		if err = os.Rename(tmp.Name(), path); err == nil || attempt == 9 {
			return err
		}
		time.Sleep(20 * time.Millisecond)
	}
}
