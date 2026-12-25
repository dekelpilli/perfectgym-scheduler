import { Book, CancelBooking, Classes, Clubs, RememberClub, Schedule } from "../wailsjs/go/app/App"
import type { app } from "../wailsjs/go/models"
import { addDays, isoDate, longDay, moment, month, parseDay, time, weekday } from "./dates"
import { busy, confirm, errorText, h, notify } from "./dom"

const DAYS_SHOWN = 14

export interface View {
  header: HTMLElement
  body: HTMLElement
  refresh: () => Promise<void>
  /** Whether to refresh regularly while on screen. */
  live?: boolean
}

export function classesView(session: app.Session): View {
  let clubs: app.Club[] = []
  /** The selected day's classes, once loaded. */
  let classes: app.TimetableClass[] | undefined
  let date = isoDate(new Date())
  let latestRequest = 0

  const clubSelect = h("select", { aria: { label: "Club" }, onchange: () => selectClub() })
  const days = h("div", { className: "days", role: "group", aria: { label: "Day" } })
  const otherDay = h("input", { type: "date", max: "9999-12-31", aria: { label: "Another day" } })
  otherDay.onchange = () => otherDay.value && otherDay.validity.valid && selectDay(otherDay.value)
  const filter = h("input", {
    type: "search",
    placeholder: "Class, trainer or time",
    aria: { label: "Filter classes" },
    oninput: () => renderClasses(),
  })
  const heading = h("h1")
  const list = h("div", { className: "timetable" })

  const header = h("div", { className: "pickers" }, h("div", { className: "picker-row" }, clubSelect, otherDay), days)
  const body = h("main", {}, h("div", { className: "list-head" }, heading, filter), list)

  const club = () => clubs.find((c) => String(c.id) === clubSelect.value)

  function selectClub() {
    void load()
    RememberClub(Number(clubSelect.value)).catch((e) => notify(errorText(e), "problem"))
  }

  function selectDay(next: string) {
    date = next
    void load()
  }

  function renderDays() {
    const today = new Date()
    otherDay.min = isoDate(today)
    otherDay.value = date
    days.replaceChildren(
      ...Array.from({ length: DAYS_SHOWN }, (_, i) => {
        const day = addDays(today, i)
        const iso = isoDate(day)
        return h(
          "button",
          {
            className: "day",
            onclick: () => selectDay(iso),
            aria: { pressed: String(iso === date), label: longDay(day) },
          },
          h("span", {}, i === 0 ? "Today" : weekday(day)),
          h("strong", {}, String(day.getDate())),
          h("span", {}, month(day)),
        )
      }),
    )
  }

  function message(text: string, ...extra: Node[]) {
    list.replaceChildren(h("div", { className: "empty" }, h("p", {}, text), ...extra))
  }

  /** Loads the selected day. A quiet load keeps any loaded list on screen. */
  async function load(quiet = false) {
    const request = ++latestRequest
    renderDays()
    heading.textContent = longDay(parseDay(date))
    quiet &&= classes !== undefined
    if (!quiet) {
      classes = undefined
      message("Loading classes…")
    }
    try {
      if (clubs.length === 0) {
        const loaded = await Clubs()
        if (request !== latestRequest) return
        clubs = loaded
        clubSelect.replaceChildren(...clubs.map((c) => h("option", { value: String(c.id) }, c.name)))
        const last = clubs.find((c) => c.id === session.lastClubId)
        if (last) clubSelect.value = String(last.id)
      }
      const selected = club()
      if (!selected) return message("This gym has no clubs with a class timetable.")
      const loaded = await Classes(selected.id, date)
      if (request !== latestRequest) return
      classes = loaded
      renderClasses()
    } catch (e) {
      if (request !== latestRequest) return
      if (quiet) return notify(errorText(e), "problem")
      message(errorText(e), h("button", { className: "quiet", onclick: () => void load() }, "Try again"))
    }
  }

  function renderClasses() {
    if (!classes) return
    const words = filter.value.toLowerCase().split(/\s+/).filter(Boolean)
    const shown = classes.filter((c) => {
      const text = `${c.name} ${c.trainer} ${time(new Date(c.start))}`.toLowerCase()
      return words.every((word) => text.includes(word))
    })
    if (classes.length === 0) return message("No classes on this day.")
    if (shown.length === 0) return message(`No classes match “${filter.value}”.`)

    const slots = new Map<string, app.TimetableClass[]>()
    for (const c of shown) {
      const slot = time(new Date(c.start))
      slots.set(slot, [...(slots.get(slot) ?? []), c])
    }
    list.replaceChildren(
      ...[...slots].map(([slot, entries]) =>
        h("section", { className: "slot" }, h("h2", {}, slot), h("ul", {}, ...entries.map(classRow))),
      ),
    )
  }

  function classRow(c: app.TimetableClass): HTMLElement {
    return h(
      "li",
      { className: c.action === "started" ? "class over" : "class" },
      h(
        "div",
        { className: "class-name" },
        h("h3", {}, c.name),
        h("p", {}, [c.trainer, `${c.minutes} min`].filter(Boolean).join(", ")),
      ),
      h("p", { className: "spaces" }, spacesText(c)),
      h("div", { className: "action" }, ...action(c)),
    )
  }

  function spacesText(c: app.TimetableClass): string {
    if (c.action === "schedule") return `Opens ${moment(c.opensAt)}`
    if (c.available > 0) return `${c.available} of ${c.limit} places left`
    return c.limit > 0 ? `All ${c.limit} places taken` : ""
  }

  /** Runs a change, then shows the timetable's new state either way. */
  const change = (button: HTMLButtonElement, run: () => Promise<string>) =>
    busy(button, async () => {
      try {
        notify(await run())
      } finally {
        await load(true)
      }
    })

  function action(c: app.TimetableClass): HTMLElement[] {
    const selected = club()!
    const day = date
    const button = (className: string, text: string, onclick: (b: HTMLButtonElement) => void) => {
      const b = h("button", { className, aria: { label: `${text}: ${c.name}` } }, text)
      b.onclick = () => onclick(b)
      return b
    }
    if (c.scheduledId) {
      return [
        h("span", { className: "status scheduled" }, "Scheduled"),
        button("quiet", "Cancel", (b) =>
          change(b, async () => {
            await CancelBooking(c.scheduledId)
            return `Cancelled the scheduled booking for ${c.name}`
          }),
        ),
      ]
    }
    switch (c.action) {
      case "book":
        return [button("primary", "Book", (b) => change(b, () => Book(selected.id, day, c.id, false)))]
      case "waitlist":
        return [button("quiet", "Join waitlist", (b) => change(b, () => Book(selected.id, day, c.id, true)))]
      case "schedule":
        return [button("schedule", "Schedule", (b) => void schedule(b, c, selected, day))]
      case "booked":
        return [h("span", { className: "status booked" }, "Booked")]
      case "waitlisted":
        return [h("span", { className: "status waitlisted" }, "On waitlist")]
      case "started":
        return [h("span", { className: "status" }, "Started")]
    }
    return [h("span", { className: "status" }, c.reason)]
  }

  async function schedule(button: HTMLButtonElement, c: app.TimetableClass, selected: app.Club, day: string) {
    const opens = new Date(c.opensAt)
    const joinWaitlist = h("input", { type: "checkbox", checked: true })
    const confirmed = await confirm(
      `Schedule ${c.name}?`,
      "Schedule",
      "Not now",
      h("p", {}, `${longDay(new Date(c.start))} at ${time(new Date(c.start))}, ${selected.name}.`),
      h(
        "p",
        {},
        opens > new Date()
          ? `Booking should open on ${longDay(opens)} at ${time(opens)}. ${session.requirement}`
          : "Booking should already be open, so this will start trying in about a minute.",
      ),
      h("label", { className: "tick" }, joinWaitlist, "Join the waitlist if the class is full"),
    )
    if (!confirmed) return
    await change(button, async () => {
      await Schedule(selected.id, selected.name, day, c.id, joinWaitlist.checked)
      return `Scheduled ${c.name}`
    })
  }

  return { header, body, refresh: () => load(true) }
}
