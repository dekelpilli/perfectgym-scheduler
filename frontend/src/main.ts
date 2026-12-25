import { Resume, SetWindowHours, SignOut } from "../wailsjs/go/app/App"
import { app } from "../wailsjs/go/models"
import { classesView, type View } from "./classes"
import { busy, confirm, errorText, h, notify, openDialog } from "./dom"
import { scheduledView } from "./scheduled"
import { signInView } from "./signin"
import "./style.css"

const root = document.getElementById("app")!
let current: View | undefined

function showSignIn(session: app.Session) {
  current = undefined
  root.replaceChildren(signInView(session, showApp))
}

function showApp(session: app.Session) {
  const views = { classes: classesView(session), scheduled: scheduledView() }
  const content = h("div", { className: "content" })
  const pickers = h("div")

  const tab = (name: keyof typeof views, text: string) =>
    h("button", { className: "tab", onclick: () => select(name) }, text)
  const tabs = { classes: tab("classes", "Classes"), scheduled: tab("scheduled", "Scheduled") }

  function select(name: keyof typeof views) {
    current = views[name]
    for (const [key, button] of Object.entries(tabs)) {
      button.setAttribute("aria-pressed", String(key === name))
    }
    pickers.replaceChildren(current.header)
    content.replaceChildren(current.body)
    void current.refresh()
  }

  root.replaceChildren(
    h(
      "header",
      {},
      h(
        "nav",
        {},
        tabs.classes,
        tabs.scheduled,
        h("button", { className: "tab settings", onclick: () => settings(session) }, "Settings"),
      ),
      pickers,
    ),
    content,
  )
  if (session.problem) notify(session.problem, "problem")
  select("classes")
}

function settings(session: app.Session) {
  const hours = h("input", { type: "number", min: "1", required: true, value: String(session.windowHours) })
  const save = h("button", { className: "primary", type: "submit" }, "Save")
  const close = h("button", { className: "quiet", type: "button", onclick: () => dialog.close() }, "Close")
  const signOut = h("button", { className: "quiet", type: "button" }, "Sign out")
  const dialog: HTMLDialogElement = openDialog(
    h(
      "form",
      {
        onsubmit: (e) => {
          e.preventDefault()
          void busy(save, async () => {
            await SetWindowHours(hours.valueAsNumber)
            session.windowHours = hours.valueAsNumber
            dialog.close()
            notify("Saved")
            void current?.refresh()
          })
        },
      },
      h("h2", {}, "Settings"),
      h("label", {}, "Hours before a class that booking opens", hours),
      h("p", {}, "Scheduled bookings move to match."),
      h(
        "div",
        { className: "dialog-actions" },
        close,
        save,
      ),
      h("div", { className: "account" }, h("p", {}, `Signed in as ${session.login}`), signOut),
    ),
  )
  signOut.onclick = async () => {
    dialog.close()
    const sure = await confirm("Sign out?", "Sign out", "Stay signed in", h("p", {}, "This cancels all your scheduled bookings. Classes you've already booked stay booked."))
    if (!sure) return
    await busy(signOut, async () => {
      await SignOut()
      showSignIn(app.Session.createFrom({ ...session, signedIn: false, login: "", problem: "" }))
    })
  }
}

window.addEventListener("focus", () => void current?.refresh())
setInterval(() => {
  if (current?.live) void current.refresh()
}, 5000)

root.replaceChildren(h("p", { className: "starting" }, "Signing in…"))
Resume().then(
  (session) => (session.signedIn ? showApp(session) : showSignIn(session)),
  (e) => showSignIn(app.Session.createFrom({ url: "", login: "", problem: errorText(e) })),
)
