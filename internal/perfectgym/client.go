// Package perfectgym is a client for the PerfectGym client portal API.
package perfectgym

import (
	"bytes"
	"context"
	"encoding/base64"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net/http"
	"net/url"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"
)

// TimeLayout is the zoneless local time format used by the API.
const TimeLayout = "2006-01-02T15:04:05"

const (
	StatusBookable    = "Bookable"
	StatusAwaitable   = "Awaitable"
	StatusUnavailable = "Unavailable"
	StatusFullBooked  = "FullBooked"
	StatusBooked      = "Booked"
	StatusAwaiting    = "Awaiting"

	ReasonTooSoon = "Too soon to book"
)

var (
	ErrLoginRejected = errors.New("the gym did not accept that login and password")
	ErrClassNotFound = errors.New("the class is no longer on the timetable")
)

// StatusError is a non-2xx API response.
type StatusError struct {
	Code int
}

func (e *StatusError) Error() string {
	return fmt.Sprintf("the gym's website returned an error (status %d)", e.Code)
}

type Club struct {
	ID   int    `json:"Id"`
	Name string `json:"Name"`
}

type Class struct {
	ID               int    `json:"Id"`
	Status           string `json:"Status"`
	StatusReason     string `json:"StatusReason"`
	Name             string `json:"Name"`
	StartTime        string `json:"StartTime"`
	Duration         string `json:"Duration"`
	Trainer          string `json:"Trainer"`
	BookingIndicator struct {
		Limit     int `json:"Limit"`
		Available int `json:"Available"`
	} `json:"BookingIndicator"`
}

// Start interprets the class start time in the given location.
func (c Class) Start(loc *time.Location) (time.Time, error) {
	return time.ParseInLocation(TimeLayout, c.StartTime, loc)
}

type Client struct {
	baseURL  string
	login    string
	password string
	http     *http.Client

	mu     sync.Mutex
	token  string
	expiry time.Time
}

func NewClient(baseURL, login, password string) *Client {
	return &Client{
		baseURL:  baseURL,
		login:    login,
		password: password,
		http:     &http.Client{Timeout: 20 * time.Second},
	}
}

// NormaliseURL reduces any address on the gym's site to its origin. Plain HTTP
// is only accepted for loopback hosts, because the password is sent to it.
func NormaliseURL(raw string) (string, error) {
	raw = strings.TrimSpace(raw)
	if !strings.Contains(raw, "://") {
		raw = "https://" + raw
	}
	u, err := url.Parse(raw)
	if err != nil || u.Hostname() == "" {
		return "", errors.New("enter the gym's address, e.g. https://mygym.perfectgym.com.au")
	}
	loopback := u.Hostname() == "localhost" || u.Hostname() == "127.0.0.1"
	if u.Scheme != "https" && !(u.Scheme == "http" && loopback) {
		return "", errors.New("the gym's address must start with https://")
	}
	return u.Scheme + "://" + strings.ToLower(u.Host), nil
}

// Login obtains a fresh token.
func (c *Client) Login(ctx context.Context) error {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.loginLocked(ctx)
}

func (c *Client) loginLocked(ctx context.Context) error {
	c.token = ""
	resp, err := c.send(ctx, http.MethodPost, "/Auth/Login", map[string]any{
		"RememberMe": false,
		"Login":      c.login,
		"Password":   c.password,
	}, "")
	if err != nil {
		return err
	}
	defer resp.Body.Close()
	switch {
	case resp.StatusCode == http.StatusTooManyRequests || resp.StatusCode >= 500:
		return &StatusError{Code: resp.StatusCode}
	case resp.StatusCode >= 300:
		return ErrLoginRejected
	}
	token := resp.Header.Get("jwt-token")
	if token == "" {
		return ErrLoginRejected
	}
	c.token = token
	c.expiry = tokenExpiry(token, time.Now())
	return nil
}

// tokenExpiry reads the JWT exp claim, falling back to a short lifetime.
func tokenExpiry(token string, now time.Time) time.Time {
	fallback := now.Add(10 * time.Minute)
	parts := strings.Split(token, ".")
	if len(parts) != 3 {
		return fallback
	}
	payload, err := base64.RawURLEncoding.DecodeString(parts[1])
	if err != nil {
		return fallback
	}
	var claims struct {
		Exp int64 `json:"exp"`
	}
	if json.Unmarshal(payload, &claims) != nil || claims.Exp == 0 {
		return fallback
	}
	return time.Unix(claims.Exp, 0)
}

// validToken renews the token ahead of its expiry: the timetable endpoint also
// answers anonymous requests, which would silently omit the user's bookings.
func (c *Client) validToken(ctx context.Context, rejected string) (string, error) {
	c.mu.Lock()
	defer c.mu.Unlock()
	if c.token == "" || c.token == rejected || time.Until(c.expiry) < time.Minute {
		if err := c.loginLocked(ctx); err != nil {
			return "", err
		}
	}
	return c.token, nil
}

func (c *Client) send(ctx context.Context, method, path string, body any, token string) (*http.Response, error) {
	var reader io.Reader
	if body != nil {
		encoded, err := json.Marshal(body)
		if err != nil {
			return nil, err
		}
		reader = bytes.NewReader(encoded)
	}
	req, err := http.NewRequestWithContext(ctx, method, c.baseURL+"/clientportal2"+path, reader)
	if err != nil {
		return nil, err
	}
	req.Header.Set("Accept", "application/json")
	if body != nil {
		req.Header.Set("Content-Type", "application/json")
	}
	if token != "" {
		req.Header.Set("Authorization", "Bearer "+token)
	}
	resp, err := c.http.Do(req)
	if err != nil {
		return nil, fmt.Errorf("could not reach the gym's website: %w", err)
	}
	return resp, nil
}

func (c *Client) call(ctx context.Context, method, path string, body, out any) error {
	rejected := ""
	for {
		token, err := c.validToken(ctx, rejected)
		if err != nil {
			return err
		}
		resp, err := c.send(ctx, method, path, body, token)
		if err != nil {
			return err
		}
		if resp.StatusCode == http.StatusUnauthorized && rejected == "" {
			resp.Body.Close()
			rejected = token
			continue
		}
		defer resp.Body.Close()
		if resp.StatusCode < 200 || resp.StatusCode >= 300 {
			return &StatusError{Code: resp.StatusCode}
		}
		if out == nil {
			return nil
		}
		if err := json.NewDecoder(resp.Body).Decode(out); err != nil {
			return fmt.Errorf("could not read the gym's response: %w", err)
		}
		return nil
	}
}

// Clubs returns the clubs with a timetable, in alphabetical order.
func (c *Client) Clubs(ctx context.Context) ([]Club, error) {
	var clubs []Club
	if err := c.call(ctx, http.MethodGet, "/Clubs/GetAvailableClassesClubs", nil, &clubs); err != nil {
		return nil, err
	}
	slices.SortFunc(clubs, func(a, b Club) int {
		return strings.Compare(strings.ToLower(a.Name), strings.ToLower(b.Name))
	})
	return clubs, nil
}

// Classes returns a club's classes for a date (YYYY-MM-DD), in start order.
func (c *Client) Classes(ctx context.Context, clubID int, date string) ([]Class, error) {
	var calendar struct {
		CalendarData []struct {
			Classes []Class `json:"Classes"`
		} `json:"CalendarData"`
	}
	body := map[string]any{"clubId": clubID, "date": date}
	if err := c.call(ctx, http.MethodPost, "/Classes/ClassCalendar/DailyClasses", body, &calendar); err != nil {
		return nil, err
	}
	classes := []Class{}
	for _, hour := range calendar.CalendarData {
		classes = append(classes, hour.Classes...)
	}
	slices.SortStableFunc(classes, func(a, b Class) int {
		return strings.Compare(a.StartTime, b.StartTime)
	})
	return classes, nil
}

// Class looks a class up through the daily timetable, the only endpoint which
// reports why a class is unavailable.
func (c *Client) Class(ctx context.Context, clubID int, date string, classID int) (Class, error) {
	classes, err := c.Classes(ctx, clubID, date)
	if err != nil {
		return Class{}, err
	}
	for _, class := range classes {
		if class.ID == classID {
			return class, nil
		}
	}
	return Class{}, ErrClassNotFound
}

// Book books a class, or joins its waitlist if it is full.
func (c *Client) Book(ctx context.Context, clubID, classID int) error {
	body := map[string]any{"clubId": strconv.Itoa(clubID), "classId": classID}
	return c.call(ctx, http.MethodPost, "/Classes/ClassCalendar/BookClass", body, nil)
}

var durationPart = regexp.MustCompile(`(-?\d+)([HM])`)

// Minutes parses durations such as PT45M and PT1H-15M.
func Minutes(duration string) int {
	total := 0
	for _, part := range durationPart.FindAllStringSubmatch(duration, -1) {
		n, _ := strconv.Atoi(part[1])
		if part[2] == "H" {
			n *= 60
		}
		total += n
	}
	return total
}
