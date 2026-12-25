//go:build !windows

// Package notify shows desktop notifications.
package notify

func Show(title, body string) error { return nil }
