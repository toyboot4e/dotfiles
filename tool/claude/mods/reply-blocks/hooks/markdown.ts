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
