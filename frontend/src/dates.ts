const format = (options: Intl.DateTimeFormatOptions) => {
  const formatter = new Intl.DateTimeFormat("en-AU", options)
  return (date: Date) => formatter.format(date)
}

export const time = format({ hour: "2-digit", minute: "2-digit", hourCycle: "h23" })
export const weekday = format({ weekday: "short" })
export const longDay = format({ weekday: "long", day: "numeric", month: "long" })
export const shortDay = format({ weekday: "short", day: "numeric", month: "short" })
export const month = format({ month: "short" })

/** The local calendar date as YYYY-MM-DD. */
export function isoDate(date: Date): string {
  const pad = (n: number) => String(n).padStart(2, "0")
  return `${date.getFullYear()}-${pad(date.getMonth() + 1)}-${pad(date.getDate())}`
}

export function parseDay(iso: string): Date {
  const [year, monthNumber, day] = iso.split("-").map(Number)
  return new Date(year, monthNumber - 1, day)
}

export function addDays(date: Date, days: number): Date {
  return new Date(date.getFullYear(), date.getMonth(), date.getDate() + days)
}
