import { expect, test } from 'claude-code/testing'

import { isNamed, only, summaryOf } from '../hooks/register'

const DIFF = {
  files: [{ filePath: '/repo/src/a.ts', hunks: [{ oldStart: 1, oldLines: 2, newStart: 1, newLines: 2, lines: [' keep', '-old', '+new', '+more'] }] }],
  moreFiles: 0,
}
const hunks = DIFF.files[0]!.hunks
const BOTH = {
  files: [DIFF.files[0]!, { filePath: '/repo/b.ts', hunks }],
  moreFiles: 0,
  changedFiles: ['/repo/src/a.ts', '/repo/b.ts'],
  changedLines: [{ added: 2, removed: 1 }, null],
}

const result = (output: unknown, props = {}) =>
  ({
    plugin: 'bash-diff-fold',
    surface: 'terminal',
    component: 'ToolResult',
    requestId: 'call',
    props: { tool_use_id: 'call', tool: 'Bash', output, isErrored: false, ...props },
    viewport: { columns: 100, rows: 40 },
  }) as const

test('a diff is summed up by its file, or by how many', () => {
  expect(summaryOf(DIFF, '/repo')).toBe('src/a.ts +2 -1')
  expect(summaryOf(DIFF, '/elsewhere/')).toBe('/repo/src/a.ts +2 -1')
  expect(summaryOf({ ...DIFF, moreFiles: 2 }, '/repo')).toBe('3 files +2 -1')
})

test('a file belongs to its command when the command names it', () => {
  expect(isNamed("sed -i '' s/x/y/ src/a.ts", '/repo/src/a.ts', '/repo')).toBe(true)
  expect(isNamed('cd src && sed -i s/x/y/ a.ts', '/repo/src/a.ts', '/repo')).toBe(true)
  expect(isNamed("python3 -c 'open(\"/repo/src/a.ts\")'", '/repo/src/a.ts', '/elsewhere')).toBe(true)
  expect(isNamed('cat data.ts a.tsx', '/repo/src/a.ts', '/repo')).toBe(false)
  expect(isNamed('just tangle', '/repo/init.el', '/repo')).toBe(false)
  expect(only(BOTH, path => path.endsWith('b.ts'))).toMatchObject({
    files: [{ filePath: '/repo/b.ts' }],
    changedFiles: ['/repo/b.ts'],
    changedLines: [null],
  })
})

test('the diff is folded until a click, and left alone where there is none to fold', async ($, on) => {
  const drawn: unknown[] = []
  on('session.cwd', () => ({ value: '/repo' }) as never)
  on('ui.render', ($, e) => {
    if (e.component === 'ToolResult') drawn.push((e.props as { output: { bashEditDiff?: unknown } }).output.bashEditDiff)
    const { Text } = $.ui.resolve(e)
    return <Text>stdout</Text>
  })

  const ui = await $.ui.mount(result({ stdout: 'ok', bashEditDiff: DIFF }))
  expect((await ui.find({ key: 'diff' }))?.props).toMatchObject({ label: '▸ Show the diff of src/a.ts +2 -1' })
  await ui.press({ key: 'diff' })
  expect((await ui.find({ key: 'diff' }))?.props).toMatchObject({ label: '▾ Hide the diff of src/a.ts +2 -1' })
  expect(drawn).toEqual([undefined, DIFF])
  await ui.unmount()

  drawn.length = 0
  const row = await $.ui.mount({
    ...result(null),
    component: 'ToolUse',
    requestId: 'mixed',
    props: { tool_use_id: 'mixed', tool: 'Bash', input: { command: 'sed -i s/x/y/ b.ts' }, isRunning: false, isErrored: false, isInterrupted: false },
  } as never)
  drawn.length = 0
  const mixed = await $.ui.mount({ ...result(null), requestId: 'mixed', props: { ...result(null).props, tool_use_id: 'mixed', output: { stdout: 'ok', bashEditDiff: BOTH } } })
  expect((await mixed.find({ key: 'diff' }))?.props).toMatchObject({ label: '▸ Show the diff of src/a.ts +2 -1' })
  expect(drawn).toMatchObject([{ files: [{ filePath: '/repo/b.ts' }] }])
  await mixed.unmount()
  await row.unmount()

  for (const one of [result({ stdout: 'ok' }), result({ stdout: 'ok', bashEditDiff: DIFF }, { isExpanded: true })]) {
    const plain = await $.ui.mount(one)
    expect(await plain.find({ key: 'diff' })).toBe(undefined)
    await plain.unmount()
  }
})
