import { expect, test } from 'claude-code/testing'

import { blocksOf, mergeFences, tableWidth } from '../hooks/markdown'

const TABLE = '| a | b |\n|---|:-:|\n| 1 | x \\| y |'
const kinds = (text: string) => blocksOf(text).map(block => block.kind)

const reply = (text: string, props = {}) =>
  ({
    plugin: 'reply-blocks',
    surface: 'terminal',
    component: 'AssistantMessage',
    requestId: text,
    props: { text, isFirstOfReply: true, ...props },
    viewport: { columns: 100, rows: 40 },
  }) as const

test('tables and alerts are cut out of the prose around them', () => {
  expect(blocksOf(`Before\n\n${TABLE}\n\n> [!WARNING]\n> Mind\n>\n> - the gap\n\nAfter\n`)).toEqual([
    { kind: 'prose', text: 'Before' },
    { kind: 'table', text: TABLE },
    { kind: 'alert', alert: 'warning', text: 'Mind\n\n- the gap' },
    { kind: 'prose', text: 'After' },
  ])
  expect(blocksOf(`Lead\n${TABLE}\n> quote`).map(block => block.text)).toEqual(['Lead', TABLE, '> quote'])
  expect(kinds('a | b\n--- | ---\n1 | 2')).toEqual(['table'])
})

test('what only looks like one stays prose', () => {
  expect(kinds(`\`\`\`md\n${TABLE}\n> [!NOTE]\n> x\n\`\`\``)).toEqual(['prose'])
  expect(kinds(`~~~~\n~~~\n${TABLE}\n~~~~`)).toEqual(['prose'])
  expect(kinds('- item\n\n  | a | b |\n  |---|---|\n  | 1 | 2 |')).toEqual(['prose'])
  expect(kinds('> [!NOTE] with text\n> x\n\n> [!OTHER]\n> x\n\n> > [!NOTE]')).toEqual(['prose'])
  expect(kinds('a | b\n---\nc')).toEqual(['prose'])
  expect(kinds('| a | b |\n|---|\n')).toEqual(['prose'])
  expect(kinds('')).toEqual([])
})

test('back-to-back fences of one language join into one', () => {
  expect(mergeFences('Run:\n\n```\na\n```\n```\nb\n```\n\n```\nc\n```\nEnd')).toBe('Run:\n\n```\na\nb\nc\n```\nEnd')
  expect(mergeFences('```sh\na\n```\n```py\nb\n```')).toBe('```sh\na\n```\n```py\nb\n```')
  expect(mergeFences('```\na\n```\ntext\n```\nb\n```')).toBe('```\na\n```\ntext\n```\nb\n```')
  expect(mergeFences('````\n```\n````\n~~~\nb\n~~~')).toBe('````\n```\n````\n~~~\nb\n~~~')
})

test('a table is as wide as its widest cells, wide characters counting twice', () => {
  expect(tableWidth(TABLE)).toBe(1 + (3 + 3) + (5 + 3))
  expect(tableWidth('| 名前 | `x` |\n|---|---|\n| [link](https://e.x) | **bold** |')).toBe(1 + (4 + 3) + (4 + 3))
})

test('a table too wide to leave room beside it has its button above', async ($, on) => {
  on('env.get', () => ({ value: '/Users/me' }))
  const wide = `| ${'a'.repeat(90)} |\n|---|\n| 1 |`
  const floating = async (text: string) => {
    const ui = await $.ui.mount(reply(text))
    const boxes = await ui.findAll({ type: 'Box' })
    await ui.unmount()
    return boxes.some(box => box.props.position === 'absolute')
  }
  expect(await floating(TABLE)).toBe(false)
  expect(await floating(wide)).toBe(true)
})

test('a reply is drawn in pieces, and its table copies as markdown', async ($, on) => {
  const pieces: unknown[] = []
  const copied: string[] = []
  const toasts: string[] = []
  on('env.get', () => ({ value: '/Users/me' }))
  on('ui.copy', (_, e) => {
    copied.push(e.text)
    return { value: { isCopied: copied.length === 1 } } as never
  })
  on('ui.toast', (_, e) => {
    toasts.push(JSON.stringify(e))
    return { value: undefined } as never
  })
  on('ui.render', ($, e) => {
    const { text, isFirstOfReply } = e.props as { text: string; isFirstOfReply: boolean }
    pieces.push([text, isFirstOfReply])
    const { Text } = $.ui.resolve(e)
    return <Text>{text}</Text>
  })

  const ui = await $.ui.mount(reply(`> [!NOTE]\n> Hello\n\n${TABLE}\n\nEnd`))
  expect(pieces).toEqual([['End', false]])
  expect((await ui.findAll({ type: 'Markdown' })).map(one => one.props.text)).toEqual(['Hello', TABLE])
  expect((await ui.find({ type: 'Text', text: /⏺/ }))?.text).toBe('⏺')
  expect((await ui.find({ type: 'Text', text: /Note/ }))?.text).toBe('ⓘ Note')
  await ui.press({ key: 'copy:b1' })
  await ui.press({ key: 'copy:b1' })
  expect(copied).toEqual([TABLE, TABLE])
  expect(toasts[0]).toMatch(/Copied/)
  expect(toasts[1]).toMatch(/Could not copy/)
  await ui.unmount()

  pieces.length = 0
  const plain = await $.ui.mount(reply('Just > [!NOTE] text'))
  const summary = await $.ui.mount(reply(`${TABLE}\n`, { isSummary: true }))
  expect(pieces).toEqual([['Just > [!NOTE] text', true], [`${TABLE}\n`, true]])
  await plain.unmount()
  await summary.unmount()
})

test('code has a copy button once it is whole', async ($, on) => {
  const copied: string[] = []
  on('ui.copy', (_, e) => {
    copied.push(e.text)
    return { value: { isCopied: true } } as never
  })
  on('ui.toast', () => ({ value: undefined }) as never)
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>code</Text>
  })
  const code = (source: string, isClosed: boolean) =>
    ({ plugin: 'reply-blocks', surface: 'terminal', component: 'CodeBlock', requestId: 'c', props: { language: 'sh', source, isClosed } }) as const

  const open = await $.ui.mount(code('', false))
  expect(await open.find({ type: 'Button' })).toBe(undefined)
  await open.unmount()
  const closed = await $.ui.mount(code('ls -la', true))
  await closed.press({ key: 'copy:code' })
  expect(copied).toEqual(['ls -la'])
  await closed.unmount()
})
