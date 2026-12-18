import type { EngineInterface, Register } from 'claude-code'

const TRAILER_KEYS = ['co-authored-by', 'signed-off-by', 'reviewed-by', 'acked-by', 'reported-by', 'tested-by', 'suggested-by', 'cc', 'change-id']
const TRAILER = new RegExp(`^(?:${TRAILER_KEYS.join('|')}):\\s*\\S`, 'i')
const CONFLICTS_HEADER = /^#?\s*Conflicts:\s*$/i
const SEPARATORS = new Set([';', '&&', '||', '|', '&', '(', ')', '{', '}'])
const HEREDOC = /<<-?\s*(['"]?)(\w+)\1[^\n]*\r?\n([\s\S]*?)\r?\n\s*\2\b/g
const COMMIT_CMD = /(?:^|[\s/])git\s.*\bcommit(?![\w-])/
// Commands that can create commits, including ones whose message no pre-check can read.
const GIT_WRITE = /\bgit\b[^;&|\n]*\b(commit|commit-tree|rebase|update-ref|cherry-pick|merge|am|revert|reset|pull)\b/
const CO_AUTHORED = /^Co-Authored-By: .+ <noreply@anthropic\.com>$/

/** POSIX shell words, quote-aware as `shlex.split`; null on an unclosed quote or a trailing backslash. */
export function splitWords(text: string): string[] | null {
  const words: string[] = []
  let word = ''
  let isWord = false
  let i = 0
  while (i < text.length) {
    const c = text[i]!
    if (/\s/.test(c)) {
      if (isWord) words.push(word)
      word = ''
      isWord = false
      i++
      continue
    }
    isWord = true
    if (c === "'") {
      const end = text.indexOf("'", i + 1)
      if (end < 0) return null
      word += text.slice(i + 1, end)
      i = end + 1
    } else if (c === '"') {
      i++
      for (;;) {
        if (i >= text.length) return null
        const d = text[i]!
        if (d === '"') {
          i++
          break
        }
        if (d === '\\' && (text[i + 1] === '"' || text[i + 1] === '\\')) {
          word += text[i + 1]
          i += 2
        } else {
          word += d
          i++
        }
      }
    } else if (c === '\\') {
      if (i + 1 >= text.length) return null
      word += text[i + 1]
      i += 2
    } else {
      word += c
      i++
    }
  }
  if (isWord) words.push(word)
  return words
}

/** The words of each `git ... commit ...` invocation. */
export function commitSegments(command: string): string[][] {
  const words = splitWords(command) ?? command.match(/\S+/g) ?? []
  const segments: string[][] = []
  words.forEach((word, i) => {
    if (word !== 'git' && !word.endsWith('/git')) return
    const segment: string[] = []
    for (const next of words.slice(i + 1)) {
      if (SEPARATORS.has(next)) break
      segment.push(next)
    }
    if (segment.includes('commit')) segments.push(segment)
  })
  return segments
}

type Source = { kind: 'm'; text: string } | { kind: 'f'; path: string }

/** What `-m`/`-F` give, short-flag clusters such as `-am msg` included; heredoc-fed values are left to `commitHeredocs`. */
export function optionSources(words: readonly string[]): Source[] {
  const sources: Source[] = []
  let i = 0
  while (i < words.length) {
    const word = words[i]!
    const next = words[i + 1]
    i++
    let kind: string | undefined
    let value: string | undefined
    if (word === '--message' || word === '--file') {
      kind = word[2]
      value = next
      i++
    } else if (word.startsWith('--message=') || word.startsWith('--file=')) {
      kind = word[2]
      value = word.slice(word.indexOf('=') + 1)
    } else if (!word.startsWith('--')) {
      const hit = /^-[a-zA-Z]*?([mF])([\s\S]*)$/.exec(word)
      if (hit) {
        kind = hit[1]!.toLowerCase()
        value = hit[2]
        if (!value) {
          value = next
          i++
        }
      }
    }
    if (value === undefined || value.includes('<<')) continue
    if (kind === 'm') sources.push({ kind, text: value })
    else if (kind === 'f' && value !== '-') sources.push({ kind, path: value })
  }
  return sources
}

/** Bodies of heredocs whose `<<` belongs to a `git commit` command. */
export function commitHeredocs(command: string): string[] {
  const bodies: string[] = []
  for (const hit of command.matchAll(HEREDOC)) {
    const line = command.slice(command.lastIndexOf('\n', hit.index - 1) + 1, hit.index)
    const last = line.split(/&&|\|\||;|\|/).pop() ?? ''
    if (COMMIT_CMD.test(` ${last}`)) bodies.push(hit[3]!)
  }
  return bodies
}

export function paragraphs(message: string): string[][] {
  const found: string[][] = []
  let current: string[] = []
  for (const line of message.split(/\r?\n/)) {
    if (line.trim()) current.push(line)
    else if (current.length) {
      found.push(current)
      current = []
    }
  }
  if (current.length) found.push(current)
  return found
}

/** Whether a paragraph after the subject is comments, a conflict list, or trailers. */
export function isAllowedTail(paragraph: readonly string[]): boolean {
  if (paragraph.every(line => line.trimStart().startsWith('#'))) return true
  if (CONFLICTS_HEADER.test(paragraph[0]!) && paragraph.slice(1).every(line => line.trim())) return true
  return paragraph.every(line => TRAILER.test(line.trim()))
}

/** The first paragraph after the subject that is neither comments, conflicts nor trailers. */
export function offendingParagraph(message: string): string | undefined {
  return paragraphs(message)
    .slice(1)
    .find(paragraph => !isAllowedTail(paragraph))?.[0]
    ?.trim()
}

/** Why a new commit's message fails the trailer rule, or undefined. */
export function trailerProblem(message: string): string | undefined {
  if (message.endsWith('\n\n')) return 'ends with a blank line after the trailer'
  const last = message.replace(/\n+$/, '').split('\n').pop() ?? ''
  return CO_AUTHORED.test(last) ? undefined : 'does not end with the Co-Authored-By trailer'
}

const absolute = (path: string, cwd: string) => (/^[/~]/.test(path) ? path : `${cwd.replace(/\/$/, '')}/${path}`)

async function messagesOf($: EngineInterface, command: string, cwd: string): Promise<string[]> {
  const messages: string[] = []
  for (const segment of commitSegments(command)) {
    const parts: string[] = []
    for (const source of optionSources(segment)) {
      if (source.kind === 'm') parts.push(source.text)
      else {
        const text = await $.fs.read(absolute(source.path, cwd)).catch(() => undefined)
        if (typeof text === 'string') parts.push(text)
      }
    }
    // Git joins repeated -m/-F values as paragraphs of one message.
    if (parts.length) messages.push(parts.join('\n\n'))
  }
  return [...messages, ...commitHeredocs(command)]
}

async function git($: EngineInterface, cwd: string, ...args: string[]): Promise<string | undefined> {
  const { exitCode, stdout } = await $.process.run(['git', '-C', cwd, ...args])
  return exitCode === 0 ? stdout : undefined
}

async function unpushed($: EngineInterface, cwd: string): Promise<Set<string> | undefined> {
  const out = await git($, cwd, 'rev-list', 'HEAD', '--not', '--remotes')
  return out === undefined ? undefined : new Set(out.split(/\s+/).filter(Boolean))
}

export const register: Register = on => {
  on('tool.call', { tool: 'Bash' }, async ($, e, next) => {
    const cwd = await $.session.cwd()

    for (const message of await messagesOf($, e.command, cwd)) {
      const offending = offendingParagraph(message)
      if (offending !== undefined)
        return {
          deny:
            'Commit messages carry a subject paragraph only. No explanatory body paragraphs; after the subject, only comment lines, a `Conflicts:` file list, ' +
            'or attribution trailers such as Co-Authored-By are allowed; issue references (Refs/Fixes/Closes/See-also) are not. ' +
            `Offending paragraph starts: ${JSON.stringify(offending)}`,
        }
    }

    if (!GIT_WRITE.test(e.command)) return next(e)
    const before = await unpushed($, cwd)
    const ran = await next(e)
    const after = before && (await unpushed($, cwd))
    if (!before || !after || ran.deny !== undefined) return ran

    const bad: string[] = []
    for (const sha of [...after].filter(sha => !before.has(sha)).sort()) {
      const raw = await git($, cwd, 'cat-file', 'commit', sha)
      if (raw === undefined) continue
      const split = raw.indexOf('\n\n')
      const message = split < 0 ? raw : raw.slice(split + 2)
      const problem = trailerProblem(message)
      if (problem) bad.push(`${sha.slice(0, 10)} ${JSON.stringify(message.split('\n')[0])}: ${problem}`)
    }
    if (!bad.length) return ran
    const note =
      'New commits must end with `Co-Authored-By: ... <noreply@anthropic.com>` and no blank line after it; ' +
      'pipe reused messages through `git stripspace`. Rewrite these:\n' +
      bad.join('\n')
    return { ...ran, context: [...(ran.context ?? []), note] }
  }).catch(($, e, next) => next(e))
}
