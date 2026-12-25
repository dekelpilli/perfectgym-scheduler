//go:build !windows

// Package awake prevents the computer from sleeping during a booking.
package awake

func Keep() (release func()) { return func() {} }
