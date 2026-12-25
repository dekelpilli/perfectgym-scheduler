package main

import (
	"embed"
	"flag"
	"log"

	"github.com/wailsapp/wails/v2"
	"github.com/wailsapp/wails/v2/pkg/options"
	"github.com/wailsapp/wails/v2/pkg/options/assetserver"

	"perfectgym-scheduler/internal/app"
	"perfectgym-scheduler/internal/notify"
	"perfectgym-scheduler/internal/scheduler"
	"perfectgym-scheduler/internal/store"
)

//go:embed all:frontend/dist
var assets embed.FS

func main() {
	bookingID := flag.String(scheduler.BookFlag, "", "run the scheduled booking with this id, without opening a window")
	flag.Parse()

	s, err := store.Default()
	if err != nil {
		log.Fatal(err)
	}
	sched, err := scheduler.New()
	if err != nil {
		log.Fatal(err)
	}
	if *bookingID != "" {
		if err := app.RunBooking(s, sched, notify.Show, *bookingID); err != nil {
			log.Fatal(err)
		}
		return
	}

	err = wails.Run(&options.App{
		Title:            "PerfectGym Scheduler",
		Width:            1080,
		Height:           780,
		MinWidth:         720,
		MinHeight:        480,
		BackgroundColour: options.NewRGB(255, 255, 255),
		AssetServer:      &assetserver.Options{Assets: assets},
		Bind:             []any{app.New(s, sched)},
	})
	if err != nil {
		log.Fatal(err)
	}
}
