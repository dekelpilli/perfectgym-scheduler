type Child = Node | string | false | null | undefined

type Props<K extends keyof HTMLElementTagNameMap> = Partial<HTMLElementTagNameMap[K]> & {
  aria?: Record<string, string>
}

/** Creates an element. Text is always inserted as text, never as markup. */
export function h<K extends keyof HTMLElementTagNameMap>(
  tag: K,
  props: Props<K> = {},
  ...children: Child[]
): HTMLElementTagNameMap[K] {
  const { aria, ...rest } = props
  const element = Object.assign(document.createElement(tag), rest)
  for (const [name, value] of Object.entries(aria ?? {})) {
    element.setAttribute(`aria-${name}`, value)
  }
  element.append(...children.filter((c): c is Node | string => !!c || c === ""))
  return element
}

export const errorText = (e: unknown): string => {
  const text = e instanceof Error ? e.message : String(e)
  return text.charAt(0).toUpperCase() + text.slice(1)
}

let noticeTimer: number | undefined

export function notify(message: string, kind: "done" | "problem" = "done") {
  const notice = document.getElementById("notice")!
  notice.textContent = message
  notice.className = kind
  clearTimeout(noticeTimer)
  noticeTimer = window.setTimeout(() => (notice.className = ""), kind === "done" ? 5000 : 10000)
}

/** Disables a button while its action runs, and reports any failure. */
export async function busy(button: HTMLButtonElement, action: () => Promise<void>) {
  button.disabled = true
  try {
    await action()
  } catch (e) {
    notify(errorText(e), "problem")
  } finally {
    button.disabled = false
  }
}

/** Shows a dialog and resolves to true if the user confirms. */
export function confirm(title: string, action: string, cancel: string, ...body: Child[]): Promise<boolean> {
  return new Promise((resolve) => {
    const dialog = h(
      "dialog",
      {},
      h("h2", {}, title),
      ...body,
      h(
        "div",
        { className: "dialog-actions" },
        h("button", { className: "quiet", onclick: () => dialog.close() }, cancel),
        h("button", { className: "primary", onclick: () => dialog.close("yes") }, action),
      ),
    )
    dialog.onclose = () => {
      dialog.remove()
      resolve(dialog.returnValue === "yes")
    }
    document.body.append(dialog)
    dialog.showModal()
  })
}
