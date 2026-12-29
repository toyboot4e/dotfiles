import { expect, test } from 'claude-code/testing'

import { cellsOf, parseCell, pngSize, styleOf } from '../hooks/image'

const png = (width: number, height: number): Uint8Array => {
  const bytes = new Uint8Array(45)
  bytes.set([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0, 0, 0, 13, 0x49, 0x48, 0x44, 0x52])
  const view = new DataView(bytes.buffer)
  view.setUint32(16, width)
  view.setUint32(20, height)
  bytes.set([0x49, 0x45, 0x4e, 0x44, 0xae, 0x42, 0x60, 0x82], 37)
  return bytes
}
const base64 = (bytes: Uint8Array) => btoa(String.fromCharCode(...bytes))

const block = (source: string, isClosed = true) =>
  ({
    plugin: 'mermaid-inline',
    surface: 'terminal',
    component: 'CodeBlock',
    requestId: source || 'open',
    props: { language: 'mermaid', source, isClosed },
    viewport: { columns: 100, rows: 40 },
  }) as const

test('a diagram keeps its proportions and fits', () => {
  expect(cellsOf({ width: 1600, height: 320 }, { width: 17, height: 39 }, 196)).toEqual({ columns: 100, rows: 9 })
  expect(cellsOf({ width: 8000, height: 320 }, { width: 8, height: 16 }, 96)).toEqual({ columns: 96, rows: 2 })
  expect(cellsOf({ width: 400, height: 8000 }, { width: 8, height: 16 }, 96)).toEqual({ columns: 4, rows: 40 })
})

test('a cut off picture, an unknown cell and a theme are told apart', () => {
  expect(pngSize(png(10, 20))).toEqual({ width: 10, height: 20 })
  expect(pngSize(png(10, 20).slice(0, 40))).toBe(undefined)
  expect(parseCell('17 39\n')).toEqual({ width: 17, height: 39 })
  expect(parseCell(' \n')).toBe(undefined)
  expect(styleOf('light').theme).toBe('default')
  expect(styleOf('dark-ansi').theme).toBe('dark')
  expect(styleOf('auto').background).toBe('white')
})

test('a fence is held, drawn, and shown as code when it fails', async ($, on) => {
  let isWritten = false
  let exitCode = 0
  const logs: string[] = []
  on('env.get', () => ({ value: '/home' }))
  on('config.list', () => ({ value: [{ key: 'theme', value: 'light' }] }) as never)
  on('state.get', () => ({ value: { value: undefined, version: 0 } }) as never)
  on('fs.write', () => ({ value: undefined }) as never)
  on('fs.read', () => {
    if (!isWritten) throw new Error('ENOENT')
    return { value: { base64: base64(png(1600, 320)) } } as never
  })
  on('ui.log', (_, e) => {
    logs.push(JSON.stringify(e))
    return { value: undefined } as never
  })
  on('process.run', (_, e) => {
    const isTmux = JSON.stringify(e).includes('client_cell_width')
    if (!isTmux && exitCode === 0) isWritten = true
    return {
      value: {
        exitCode: isTmux ? 0 : exitCode,
        stdout: isTmux ? '17 39\n' : '',
        stderr: 'Parse error on line 3',
        isStdoutTruncated: false,
        isStderrTruncated: false,
      },
    } as never
  })
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>source</Text>
  })

  const open = await $.ui.mount(block('', false))
  expect((await open.find({ type: 'Text' }))?.text).toMatch(/Drawing/)
  await open.unmount()

  const drawn = await $.ui.mount(block('graph LR\n A --> B'))
  expect((await drawn.find({ type: 'Image' }))?.props).toMatchObject({ columns: 95, rows: 8 })
  await drawn.unmount()

  isWritten = false
  exitCode = 1
  const failed = await $.ui.mount(block('graph LR\n A -->'))
  expect((await failed.find({ type: 'Text', text: /source/ }))?.text).toBe('source')
  expect(logs.join()).toMatch(/Parse error on line 3/)
  await failed.unmount()
})

test('a click flips one diagram and /mermaid flips them all', async ($, on) => {
  on('env.get', () => ({ value: '/home' }))
  on('config.list', () => ({ value: [{ key: 'theme', value: 'light' }] }) as never)
  on('fs.read', () => ({ value: { base64: base64(png(1600, 320)) } }) as never)
  on('process.run', () => ({ value: { exitCode: 0, stdout: '17 39', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } }) as never)
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>source</Text>
  })

  const ui = await $.ui.mount(block('graph LR\n X --> Y'))
  const other = await $.ui.mount(block('graph LR\n P --> Q'))
  const isPicture = async (one: typeof ui) => (await one.find({ type: 'Image' })) !== undefined
  expect([await isPicture(ui), await isPicture(other)]).toEqual([true, true])

  await ui.press({ key: 'flip' })
  expect([await isPicture(ui), await isPicture(other)]).toEqual([false, true])
  expect((await ui.find({ type: 'Text' }))?.text).toMatch(/X --> Y/)
  await ui.press({ key: 'flip' })
  expect([await isPicture(ui), await isPicture(other)]).toEqual([true, true])

  await ui.press({ key: 'flip' })
  expect((await $.command.run({ command: 'mermaid', args: '' } as never)).text).toMatch(/source/)
  expect([await isPicture(ui), await isPicture(other)]).toEqual([false, false])
  await other.press({ key: 'flip' })
  expect([await isPicture(ui), await isPicture(other)]).toEqual([false, true])

  expect((await $.command.run({ command: 'mermaid', args: '' } as never)).text).toMatch(/pictures/)
  expect([await isPicture(ui), await isPicture(other)]).toEqual([true, true])
  await ui.unmount()
  await other.unmount()
})

test('a diagram copies its source, drawn or not', async ($, on) => {
  const copied: string[] = []
  const toasts: string[] = []
  on('env.get', () => ({ value: '/home' }))
  on('config.list', () => ({ value: [{ key: 'theme', value: 'light' }] }) as never)
  on('fs.read', () => ({ value: { base64: base64(png(1600, 320)) } }) as never)
  on('process.run', () => ({ value: { exitCode: 0, stdout: '17 39', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } }) as never)
  on('ui.copy', (_, e) => {
    copied.push(e.text)
    return { value: { isCopied: copied.length === 1 } } as never
  })
  on('ui.toast', (_, e) => {
    toasts.push(JSON.stringify(e))
    return { value: undefined } as never
  })

  const source = 'graph LR\n C --> D'
  const ui = await $.ui.mount(block(source))
  expect((await ui.find({ type: 'Image' })) !== undefined).toBe(true)
  await ui.press({ key: 'copy' })
  await ui.press({ key: 'flip' })
  expect(await ui.find({ type: 'Image' })).toBe(undefined)
  await ui.press({ key: 'copy' })
  expect(copied).toEqual([source, source])
  expect(toasts[0]).toMatch(/Copied/)
  expect(toasts[1]).toMatch(/Could not copy/)
  await ui.unmount()
})

test('a drawing outlives the aborted one it waited for', async ($, on) => {
  let runs = 0
  let isWritten = false
  let abort = () => {}
  let markRunning = () => {}
  let markWaiting = () => {}
  const isRunning = new Promise<void>(resolve => (markRunning = resolve))
  const isWaiting = new Promise<void>(resolve => (markWaiting = resolve))
  let themes = 0
  const logs: string[] = []
  on('env.get', () => ({ value: '/home' }))
  on('config.list', () => {
    if (++themes === 2) markWaiting()
    return { value: [{ key: 'theme', value: 'light' }] } as never
  })
  on('fs.write', () => ({ value: undefined }) as never)
  on('fs.read', () => {
    if (!isWritten) throw new Error('ENOENT')
    return { value: { base64: base64(png(1600, 320)) } } as never
  })
  on('ui.log', (_, e) => {
    logs.push(JSON.stringify(e))
    return { value: undefined } as never
  })
  on('process.run', async (_, e) => {
    if (!JSON.stringify(e).includes('client_cell_width') && ++runs === 1) {
      await new Promise<void>(resolve => {
        abort = resolve
        markRunning()
      })
      return { deny: 'aborted' } as never
    }
    isWritten = true
    return { value: { exitCode: 0, stdout: '17 39', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } } as never
  })
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>source</Text>
  })

  const source = 'graph LR\n M --> N'
  const first = $.ui.mount(block(source))
  await isRunning
  const second = $.ui.mount({ ...block(source), requestId: 'second' })
  await isWaiting
  abort()
  const [gone, kept] = await Promise.all([first, second])
  expect(await gone.find({ type: 'Image' })).toBe(undefined)
  expect((await kept.find({ type: 'Image' }))?.props).toMatchObject({ rows: 8 })
  expect([runs, logs.length]).toEqual([2, 0])
  await gone.unmount()
  await kept.unmount()
})
