import { Resume, SignIn } from "../wailsjs/go/app/App"
import type { app } from "../wailsjs/go/models"
import { errorText, h } from "./dom"

export function signInView(session: app.Session, onSignedIn: (s: app.Session) => void): HTMLElement {
  const url = h("input", { value: session.url, placeholder: "https://mygym.perfectgym.com.au", required: true, spellcheck: false })
  const login = h("input", { value: session.login, required: true, autocomplete: "username", spellcheck: false })
  const password = h("input", { type: "password", required: true, autocomplete: "current-password" })
  const problem = h("p", { className: "form-problem", role: "alert" }, session.problem)
  const submit = h("button", { className: "primary", type: "submit" }, "Sign in")
  const retry = h("button", { className: "quiet", type: "button" }, "Try saved password again")

  const attempt = async (action: () => Promise<app.Session>) => {
    submit.disabled = retry.disabled = true
    problem.textContent = ""
    try {
      const result = await action()
      if (result.signedIn) return onSignedIn(result)
      problem.textContent = result.problem || "Enter your password to sign in."
    } catch (e) {
      problem.textContent = errorText(e)
    }
    submit.disabled = retry.disabled = false
  }

  retry.onclick = () => attempt(Resume)
  const form = h(
    "form",
    {
      onsubmit: (e) => {
        e.preventDefault()
        void attempt(() => SignIn(url.value, login.value.trim(), password.value))
      },
    },
    h("h1", {}, "Sign in to your gym"),
    h("p", {}, "Use the same details as your gym's PerfectGym website."),
    h("label", {}, "Gym website", url),
    h("label", {}, "Login", login),
    h("label", {}, "Password", password),
    problem,
    h("div", { className: "form-actions" }, submit, !!session.problem && retry),
  )
  return h("main", { className: "sign-in" }, form)
}
