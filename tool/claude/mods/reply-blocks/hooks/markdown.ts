export const ALERTS = ['note', 'tip', 'important', 'warning', 'caution'] as const
export type Alert = (typeof ALERTS)[number]

export type Block =
  | { kind: 'prose'; text: string }
  | { kind: 'table'; text: string }
  | { kind: 'alert'; alert: Alert; text: string }

const FENCE = /^ {0,3}(`{3,}(?=[^`]*$)|~{3,})/
const DELIMITER = /^\|?[ \t]*:?-+:?[ \t]*(\|[ \t]*:?-+:?[ \t]*)*\|?[ \t]*$/
const ALERT = new RegExp(`^>[ \\t]?\\[!(${ALERTS.join('|')})\\][ \\t]*$`, 'i')
// What ends a table besides an empty line.
const INTERRUPT = /^(>|#{1,6}[ \t]| {0,3}(`{3}|~{3}))/

const cellsOf = (row: string): number => row.trim().replace(/^\||(?<!\\)\|$/g, '').split(/(?<!\\)\|/).length

const isTableAt = (lines: readonly string[], at: number): boolean => {
  const [head = '', delimiter = ''] = lines.slice(at, at + 2)
  return (
    /^[^\s>]/.test(head) && head.includes('|') && delimiter.includes('|') && DELIMITER.test(delimiter) && cellsOf(head) === cellsOf(delimiter)
  )
}

/** Splits a reply at its top-level tables and alerts. Those in a list, a quote or a fence stay prose. */
export function blocksOf(text: string): Block[] {
  const lines = text.split('\n')
  const blocks: Block[] = []
  let prose: string[] = []
  let fence: string | undefined

  const endProse = () => {
    const joined = prose.join('\n').replace(/^([ \t]*\n)+|\s+$/g, '')
    if (joined) blocks.push({ kind: 'prose', text: joined })
    prose = []
  }
  const take = (from: number, isPart: (line: string) => boolean): number => {
    let end = from
    while (end < lines.length && isPart(lines[end]!)) end++
    return end
  }

  for (let at = 0; at < lines.length; ) {
    const line = lines[at]!
    const mark = FENCE.exec(line)?.[1]
    if (fence) {
      if (mark && mark[0] === fence[0] && mark.length >= fence.length && line.trim() === mark) fence = undefined
    } else if (mark) {
      fence = mark
    } else {
      const alert = ALERT.exec(line)?.[1]
      if (alert) {
        endProse()
        const end = take(at + 1, next => next.startsWith('>'))
        const body = lines.slice(at + 1, end).map(quoted => quoted.replace(/^>[ \t]?/, ''))
        blocks.push({ kind: 'alert', alert: alert.toLowerCase() as Alert, text: body.join('\n').trim() })
        at = end
        continue
      }
      if (isTableAt(lines, at)) {
        endProse()
        const end = take(at + 2, next => next.trim() !== '' && !INTERRUPT.test(next))
        blocks.push({ kind: 'table', text: lines.slice(at, end).join('\n') })
        at = end
        continue
      }
    }
    prose.push(line)
    at++
  }
  endProse()
  return blocks
}

const OPENER = /^(`{3,}|~{3,})([^`]*)$/

/** Joins fences that follow each other with only blank lines between and share an info string into one. */
export function mergeFences(text: string): string {
  const lines = text.split('\n')
  const out: string[] = []
  let fence: { mark: string; info: string } | undefined
  for (let at = 0; at < lines.length; at++) {
    const line = lines[at]!
    if (!fence) {
      const open = OPENER.exec(line)
      if (open) fence = { mark: open[1]!, info: open[2]!.trim() }
      out.push(line)
      continue
    }
    const close = /^(`{3,}|~{3,})$/.exec(line.trimEnd())?.[1]
    if (!close || close[0] !== fence.mark[0] || close.length < fence.mark.length) {
      out.push(line)
      continue
    }
    let next = at + 1
    while (next < lines.length && lines[next]!.trim() === '') next++
    const again = OPENER.exec(lines[next] ?? '')
    if (again && again[1]![0] === fence.mark[0] && again[2]!.trim() === fence.info) {
      at = next
      continue
    }
    fence = undefined
    out.push(line)
  }
  return out.join('\n')
}

const WIDE = [
  [0x1100, 0x115f], [0x2e80, 0x303e], [0x3041, 0x33ff], [0x3400, 0x4dbf], [0x4e00, 0x9fff], [0xa000, 0xa4cf],
  [0xac00, 0xd7a3], [0xf900, 0xfaff], [0xfe30, 0xfe4f], [0xff00, 0xff60], [0xffe0, 0xffe6], [0x1f300, 0x1f64f],
  [0x1f900, 0x1f9ff], [0x20000, 0x3fffd],
] as const
const ZERO = /[\u0300-\u036f\u200b-\u200f\ufe0f]/u

const cellWidth = (text: string): number => {
  let width = 0
  for (const char of text) {
    if (ZERO.test(char)) continue
    const code = char.codePointAt(0)!
    width += WIDE.some(([from, to]) => from <= code && code <= to) ? 2 : 1
  }
  return width
}

const plainOf = (cell: string): string =>
  cell
    .trim()
    .replace(/\\\|/g, '|')
    .replace(/!?\[([^\]]*)\]\([^)]*\)/g, '$1')
    .replace(/(\*\*|__|`|~~)/g, '')

/** Columns a table takes drawn whole, `│ a │ b │`; an overestimate where its cells hold markup. */
export function tableWidth(text: string): number {
  const rows = text.split('\n').filter((_, i) => i !== 1)
  const widths: number[] = []
  for (const row of rows) {
    const cells = row.trim().replace(/^\||(?<!\\)\|$/g, '').split(/(?<!\\)\|/)
    cells.forEach((cell, i) => (widths[i] = Math.max(widths[i] ?? 3, cellWidth(plainOf(cell)))))
  }
  return widths.reduce((sum, width) => sum + width + 3, 1)
}
