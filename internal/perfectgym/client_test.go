package perfectgym

import (
	"context"
	"encoding/base64"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"net/http"
	"net/http/httptest"
	"testing"
	"time"
)

func jwt(id int, expiry time.Time) string {
	claims := fmt.Sprintf(`{"exp":%d,"id":%d}`, expiry.Unix(), id)
	return "e30." + base64.RawURLEncoding.EncodeToString([]byte(claims)) + ".sig"
}

type gym struct {
	logins, bookings int
	lifetime         time.Duration
	rejectTokens     int
	loginStatus      int
	lastBody         string
}

func (g *gym) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	body, _ := io.ReadAll(r.Body)
	g.lastBody = string(body)
	if r.URL.Path == "/clientportal2/Auth/Login" {
		g.logins++
		if g.loginStatus != 0 {
			w.WriteHeader(g.loginStatus)
			return
		}
		w.Header().Set("jwt-token", jwt(g.logins, time.Now().Add(g.lifetime)))
		return
	}
	if r.Header.Get("Authorization") == "" || g.logins <= g.rejectTokens {
		w.WriteHeader(http.StatusUnauthorized)
		return
	}
	switch r.URL.Path {
	case "/clientportal2/Clubs/GetAvailableClassesClubs":
		fmt.Fprint(w, `[{"Id":1,"Name":"Glen Eira"},{"Id":2,"Name":"caulfield"},{"Id":3,"Name":"Carnegie"}]`)
	case "/clientportal2/Classes/ClassCalendar/DailyClasses":
		var q struct{ Date string }
		_ = json.Unmarshal(body, &q)
		if q.Date != "2026-03-05" {
			fmt.Fprint(w, `{"CalendarData":null}`)
			return
		}
		fmt.Fprint(w, `{"CalendarData":[{"Classes":[
			{"Id":413939,"Status":"Unavailable","StatusReason":"Too soon to book","Name":"Cycle","StartTime":"2026-03-05T06:10:00","Duration":"PT45M","BookingIndicator":{"Indicator":5,"Limit":27,"Available":27},"Trainer":"Karen Gorman"},
			{"Id":413981,"Status":"Bookable","StatusReason":null,"Name":"Body Combat","StartTime":"2026-03-05T06:00:00","Duration":"PT1H-10M","BookingIndicator":{"Indicator":5,"Limit":40,"Available":38},"Trainer":null}]}]}`)
	case "/clientportal2/Classes/ClassCalendar/BookClass":
		g.bookings++
		fmt.Fprint(w, `{"Tickets":[]}`)
	}
}

func newClient(t *testing.T, g *gym) *Client {
	if g.lifetime == 0 {
		g.lifetime = time.Hour
	}
	server := httptest.NewServer(g)
	t.Cleanup(server.Close)
	return NewClient(server.URL, "me", "secret")
}

func TestTimetable(t *testing.T) {
	ctx := context.Background()
	g := &gym{}
	c := newClient(t, g)
	clubs, err := c.Clubs(ctx)
	if err != nil || len(clubs) != 3 || clubs[0].Name != "Carnegie" || clubs[1].Name != "caulfield" {
		t.Fatalf("clubs = %v, %v", clubs, err)
	}
	classes, err := c.Classes(ctx, 1, "2026-03-05")
	if err != nil || len(classes) != 2 || classes[0].Name != "Body Combat" || classes[1].StatusReason != ReasonTooSoon {
		t.Fatalf("classes = %v, %v", classes, err)
	}
	if classes, err = c.Classes(ctx, 1, "2027-06-01"); err != nil || classes == nil || len(classes) != 0 {
		t.Fatalf("empty day = %v, %v", classes, err)
	}
	if _, err = c.Class(ctx, 1, "2026-03-05", 1); !errors.Is(err, ErrClassNotFound) {
		t.Fatalf("missing class: %v", err)
	}
	if err = c.Book(ctx, 1, 413981); err != nil || g.lastBody != `{"classId":413981,"clubId":"1"}` {
		t.Fatalf("book sent %s, %v", g.lastBody, err)
	}
	if g.logins != 1 {
		t.Errorf("logged in %d times", g.logins)
	}
}

func TestTokenRenewal(t *testing.T) {
	expiring := &gym{lifetime: 30 * time.Second}
	c := newClient(t, expiring)
	for range 2 {
		if _, err := c.Clubs(context.Background()); err != nil {
			t.Fatal(err)
		}
	}
	if expiring.logins != 2 {
		t.Errorf("logged in %d times with an expiring token, want 2", expiring.logins)
	}

	revoked := &gym{rejectTokens: 1}
	if _, err := newClient(t, revoked).Clubs(context.Background()); err != nil || revoked.logins != 2 {
		t.Errorf("after a 401: %v with %d logins", err, revoked.logins)
	}

	var status *StatusError
	refusing := &gym{rejectTokens: 99}
	if _, err := newClient(t, refusing).Clubs(context.Background()); !errors.As(err, &status) || refusing.logins != 2 {
		t.Errorf("repeated 401s: %v with %d logins", err, refusing.logins)
	}
}

func TestLoginErrors(t *testing.T) {
	if err := newClient(t, &gym{loginStatus: 401}).Login(context.Background()); !errors.Is(err, ErrLoginRejected) {
		t.Errorf("401: %v", err)
	}
	var status *StatusError
	if err := newClient(t, &gym{loginStatus: 503}).Login(context.Background()); !errors.As(err, &status) {
		t.Errorf("503: %v", err)
	}
}

func TestMinutes(t *testing.T) {
	for in, want := range map[string]int{"PT45M": 45, "PT1H": 60, "PT1H-15M": 45, "PT1H30M": 90, "": 0} {
		if got := Minutes(in); got != want {
			t.Errorf("Minutes(%q) = %d, want %d", in, got, want)
		}
	}
}

func TestNormaliseURL(t *testing.T) {
	for in, want := range map[string]string{
		"https://Gym.perfectgym.com.au/clientportal2/#/Classes": "https://gym.perfectgym.com.au",
		" gym.perfectgym.com.au ":                               "https://gym.perfectgym.com.au",
		"http://127.0.0.1:8080/x":                               "http://127.0.0.1:8080",
		"http://gym.perfectgym.com.au":                          "",
		"":                                                      "",
	} {
		if got, err := NormaliseURL(in); got != want || (err != nil) != (want == "") {
			t.Errorf("NormaliseURL(%q) = %q, %v", in, got, err)
		}
	}
}
