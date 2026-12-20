import { atom, read, update } from 'claude-code'
import type { BuiltinToolResults, Register } from 'claude-code'

type Diff = NonNullable<BuiltinToolResults['Bash']['bashEditDiff']>

// Under the text after the result's `⎿`.
const RESULT_INDENT = 5
const COMMAND_WIDTH = 80
// Under the count line's text.
const GROUP_INDENT = 2
// The calls a count line lists before it says how many more.
const MAX_LISTED = 5
// The lines of a call's result that an opened call shows.
const MAX_RESULT_LINES = 40

// The Bash calls whose diff shows in full.
const unfolded = atom({ plugin: 'tool-calls', key: 'unfolded' } as const, [])
// The count lines that list all their calls.
const openGroups = atom({ plugin: 'tool-calls', key: 'openGroups' } as const, [])
// The calls of count lines that show their input and result in full.
const openCalls = atom({ plugin: 'tool-calls', key: 'openCalls' } as const, [])

// The command of each Bash call, as its result does not carry it.
const commands = new Map<string, string>()

const escape = (text: string) => text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')

const relative = (path: string, cwd: string) => {
  const prefix = `${cwd.replace(/\/$/, '')}/`
  return path.startsWith(prefix) ? path.slice(prefix.length) : path
}

/** Whether the command names the file, by its path or its name, so that it changed it itself. */
export function isNamed(command: string, path: string, cwd: string): boolean {
  const names = [path, relative(path, cwd), path.slice(path.lastIndexOf('/') + 1)]
  return names.some(name => name && new RegExp(`(?<![\\w.-])${escape(name)}(?![\\w.-])`).test(command))
}

/** The diff of only the files that `keep` holds. */
export function only(diff: Diff, keep: (path: string) => boolean): Diff {
  const keptAt = (diff.changedFiles ?? []).map(keep)
  return {
    ...diff,
    files: diff.files.filter(file => keep(file.filePath)),
    moreFiles: 0,
    changedFiles: diff.changedFiles?.filter((_, i) => keptAt[i]),
    changedLines: diff.changedLines?.filter((_, i) => keptAt[i]),
    createdFiles: diff.createdFiles?.filter(keep),
    deletedFiles: diff.deletedFiles?.filter(keep),
  }
}

/** The first line of a command or other input, cut to fit one row. */
export function shortCommand(command: string, max = COMMAND_WIDTH): string {
  const [first = ''] = command.trim().split('\n')
  const line = first.length < command.trim().length ? `${first} …` : first
  return line.length > max ? `${line.slice(0, max - 1)}…` : line
}

/** What a call acted on, in full: a command, a path, a pattern, or nothing. */
export function target(call: { tool: string; input: unknown }, cwd: string): string {
  const input = (call.input ?? {}) as Record<string, unknown>
  const text = (key: string) => (typeof input[key] === 'string' ? (input[key] as string) : '')
  return call.tool === 'Bash'
    ? text('command')
    : relative(text('file_path') || text('notebook_path'), cwd) || text('pattern') || relative(text('path'), cwd) || text('url') || text('query')
}

/** What a call acted on, in one row: a command, a path, a pattern, or else the tool alone. */
export function describe(call: { tool: string; input: unknown }, cwd: string): string {
  const what = target(call, cwd)
  return what ? `${call.tool}: ${shortCommand(what)}` : call.tool
}

/** The text of a call's result, cut to `max` lines. */
export function resultText(call: { isRunning: boolean; output?: unknown }, max = MAX_RESULT_LINES): string {
  if (call.isRunning) return 'Running…'
  const output = call.output as Record<string, unknown> | string | undefined | null
  const field = (key: string) => (output && typeof output === 'object' ? output[key] : undefined)
  const file = field('file') as { content?: unknown } | undefined
  const results = field('results')
  const text =
    typeof output === 'string'
      ? output
      : typeof field('stdout') === 'string' || typeof field('stderr') === 'string'
        ? [field('stdout'), field('stderr')].flatMap(part => (typeof part === 'string' && part.trim() ? [part.replace(/\s+$/, '')] : [])).join('\n')
        : typeof file?.content === 'string'
          ? file.content
          : typeof field('result') === 'string'
            ? (field('result') as string)
            : typeof field('content') === 'string'
              ? (field('content') as string)
              : Array.isArray(field('filenames'))
                ? (field('filenames') as unknown[]).join('\n')
                : Array.isArray(results)
                  ? results
                      .flatMap(one => (typeof one === 'string' ? [one] : ((one as { content?: { title: string; url: string }[] }).content ?? []).map(hit => `${hit.title} ${hit.url}`)))
                      .join('\n')
                  : output == null
                    ? ''
                    : JSON.stringify(output, null, 2)
  const lines = text.replace(/\s+$/, '').split('\n')
  if (!lines.join('')) return '(No output)'
  return lines.length > max ? [...lines.slice(0, max), `… ${lines.length - max} more lines`].join('\n') : lines.join('\n')
}

/** One line for a diff: its file, or how many, and the lines it adds and removes. */
export function summaryOf(diff: Diff, cwd: string): string {
  let added = 0
  let removed = 0
  for (const line of diff.files.flatMap(file => file.hunks.flatMap(hunk => hunk.lines))) {
    if (line.startsWith('+')) added++
    else if (line.startsWith('-')) removed++
  }
  const count = diff.files.length + diff.moreFiles
  const [first] = diff.files
  return `${count === 1 && first ? relative(first.filePath, cwd) : `${count} files`} +${added} -${removed}`
}

export const register: Register = on => {
  on('tool.call', { tool: 'Bash' }, ($, e, next) => {
    commands.set(e.tool_use_id, e.command)
    return next(e)
  })

  on('ui.render', { component: 'ToolUse', props: { tool: 'Bash' } }, ($, e, next) => {
    const command = (e.props.input as { command?: unknown } | undefined)?.command
    if (typeof command === 'string') commands.set(e.props.tool_use_id, command)
    return next(e)
  })

  // A count line says only how many calls it folds, so it lists them, each opening and closing on a click.
  on('ui.render', { component: 'ToolGroup' }, async ($, e, next) => {
    if (e.props.isExpanded || !e.props.calls.length) return next(e)

    const { Box, Button, Text } = $.ui.resolve(e)
    const group = e.requestId
    const flip = (ids: readonly string[], id: string, isOpen: boolean) => (isOpen ? ids.filter(one => one !== id) : [...ids, id])
    const isListingAll = (await read($, openGroups)).includes(group)
    const opened = await read($, openCalls)
    const cwd = await $.session.cwd()
    const { calls } = e.props
    const listed = isListingAll ? calls : calls.slice(0, MAX_LISTED)
    const more = calls.length - MAX_LISTED
    const rows = listed.map((call, i) => {
      const id = call.tool_use_id ?? `${group}:${i}`
      const isOpen = opened.includes(id)
      const onPress = () => update($, openCalls, ids => flip(ids, id, isOpen))
      if (!isOpen) return <Button key={`group:${i}`} label={`▸ ${describe(call, cwd)}`} plain dimColor onPress={onPress} />
      const what = target(call, cwd)
      return (
        <Button key={`group:${i}`} label={`▾ ${describe(call, cwd)}`} plain onPress={onPress}>
          <Box flexDirection="column">
            <Text>{`▾ ${what ? `${call.tool}: ${what}` : call.tool}`}</Text>
            <Box marginLeft={GROUP_INDENT}>
              <Text dimColor>{resultText(call)}</Text>
            </Box>
          </Box>
        </Button>
      )
    })
    if (more > 0) {
      const label = isListingAll ? '▴ Fewer' : `▸ ${more} more`
      rows.push(<Button key="group:more" label={label} plain dimColor onPress={() => update($, openGroups, ids => flip(ids, group, isListingAll))} />)
    }
    return (
      <Box flexDirection="column">
        {await next(e)}
        <Box flexDirection="column" marginLeft={GROUP_INDENT}>
          {rows}
        </Box>
      </Box>
    )
  })

  on('ui.render', { component: 'ToolResult', props: { tool: 'Bash' } }, async ($, e, next) => {
    const output = e.props.output as BuiltinToolResults['Bash'] | undefined
    const diff = output?.bashEditDiff
    if (e.props.isErrored || e.props.isExpanded || !diff?.files.length) return next(e)

    const id = e.props.tool_use_id
    const cwd = await $.session.cwd()
    // Unknown, as for a call drawn before a reload, the command names nothing.
    const command = commands.get(id) ?? ''
    const isOwn = (path: string) => isNamed(command, path, cwd)
    const others = only(diff, path => !isOwn(path))
    others.moreFiles = diff.moreFiles
    if (!others.files.length && !others.moreFiles) return next(e)

    const { Box, Button } = $.ui.resolve(e)
    const isOpen = (await read($, unfolded)).includes(id)
    const toggle = () => update($, unfolded, ids => (isOpen ? ids.filter(one => one !== id) : [...ids, id]))
    const own = only(diff, isOwn)
    const shown = await next(isOpen ? e : { ...e, props: { ...e.props, output: { ...output, bashEditDiff: own.files.length ? own : undefined } } })
    const label = `${isOpen ? '▾ Hide' : '▸ Show'} the diff of ${summaryOf(others, cwd)}`
    return (
      <Box flexDirection="column">
        {shown}
        <Box marginLeft={RESULT_INDENT}>
          <Button key="diff" label={label} plain dimColor onPress={toggle} />
        </Box>
      </Box>
    )
  })
}
