import { atom, read, update } from 'claude-code'
import type { BuiltinToolResults, Register } from 'claude-code'

type Diff = NonNullable<BuiltinToolResults['Bash']['bashEditDiff']>

// Under the text after the result's `⎿`.
const RESULT_INDENT = 5

// The Bash calls whose diff shows in full.
const unfolded = atom({ plugin: 'bash-diff-fold', key: 'unfolded' } as const, [])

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
    return (
      <Box flexDirection="column">
        {shown}
        <Box marginLeft={RESULT_INDENT}>
          <Button key="diff" label={`${isOpen ? '▾ Hide' : '▸ Show'} the diff of ${summaryOf(others, cwd)}`} plain dimColor onPress={toggle} />
        </Box>
      </Box>
    )
  })
}
