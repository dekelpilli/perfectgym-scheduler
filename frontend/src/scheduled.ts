import { Bookings, CancelBooking } from "../wailsjs/go/app/App"
import type { app } from "../wailsjs/go/models"
import type { View } from "./classes"
import { shortDay, time } from "./dates"
import { busy, errorText, h, notify } from "./dom"

const STATES: Record<string, string> = {
  pending: "Scheduled",
  running: "Booking now",
  booked: "Booked",
  waitlisted: "On waitlist",
  failed: "Not booked",
  cancelled: "Cancelled",
}

const moment = (iso: string) => `${shortDay(new Date(iso))}, ${time(new Date(iso))}`

export function scheduledView(): View {
  const list = h("div")
  let previous = ""

  async function refresh() {
    try {
      const bookings = (await Bookings()) ?? []
      // Redrawing would close any open log.
      const current = JSON.stringify(bookings)
      if (current === previous) return
      previous = current
      render(bookings)
    } catch (e) {
      notify(errorText(e), "problem")
    }
  }

  function render(bookings: app.Booking[]) {
    if (bookings.length === 0) {
      list.replaceChildren(
        h("div", { className: "empty" }, h("p", {}, "Nothing scheduled. Find a class that isn't open yet and choose Schedule.")),
      )
      return
    }
    const upcoming = bookings.filter((b) => b.state === "pending" || b.state === "running")
    const past = bookings.filter((b) => !upcoming.includes(b))
    list.replaceChildren(...group("Upcoming", upcoming), ...group("Past", past))
  }

  const group = (title: string, bookings: app.Booking[]) =>
    bookings.length === 0
      ? []
      : [h("section", { className: "bookings" }, h("h1", {}, title), h("ul", {}, ...bookings.map(row)))]

  function row(b: app.Booking): HTMLElement {
    const cancel = h("button", { className: "quiet", aria: { label: `Cancel: ${b.className}` } }, "Cancel")
    cancel.onclick = () =>
      busy(cancel, async () => {
        await CancelBooking(b.id)
        notify(`Cancelled the scheduled booking for ${b.className}`)
        await refresh()
      })
    const waitlist = b.joinWaitlist ? "Will join the waitlist if full." : "Won't join the waitlist."
    return h(
      "li",
      { className: "class" },
      h(
        "div",
        { className: "class-name" },
        h("h3", {}, b.className),
        h("p", {}, [moment(b.start), b.trainer, b.clubName].filter(Boolean).join(", ")),
        h("p", { className: "outcome" }, b.state === "pending" ? `Books ${moment(b.opensAt)}. ${waitlist}` : b.outcome),
        b.log.length > 0 &&
          h(
            "details",
            {},
            h("summary", {}, "Show log"),
            h("ol", {}, ...b.log.map((l) => h("li", {}, h("time", {}, moment(l.time)), " ", l.message))),
          ),
      ),
      h(
        "div",
        { className: "action" },
        h("span", { className: `status ${b.state}` }, STATES[b.state] ?? b.state),
        b.state === "pending" && cancel,
      ),
    )
  }

  return { header: h("div"), body: h("main", {}, list), refresh }
}
