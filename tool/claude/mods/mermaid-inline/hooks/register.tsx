import { atom, read, update } from 'claude-code'
import type { EngineInterface, Register, RenderElement } from 'claude-code'

import { DEFAULT_CELL, cellsOf, mermanArgs, parseCell, pngSize, styleOf, type Size } from './image'

type Picture = Size & { png: string }

// The reply's indent, and the column a clickable card keeps at its left.
const MARGIN = 5

const isSource = atom({ plugin: 'mermaid-inline', key: 'isSource' } as const, false)
// The diagrams that show the other way round from `isSource`.
const flipped = atom({ plugin: 'mermaid-inline', key: 'flipped' } as const, [])

const pictures = new Map<string, Promise<Picture | 'aborted' | undefined>>()

async function hash(text: string): Promise<string> {
  const digest = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(text))
  return [...new Uint8Array(digest)].map(byte => byte.toString(16).padStart(2, '0')).join('')
}

async function readPicture($: EngineInterface, file: string): Promise<Picture | undefined> {
  const { base64 } = await $.fs.read(file, { as: 'bytes' })
  const size = pngSize(Uint8Array.from(atob(base64), char => char.charCodeAt(0)))
  return size && { ...size, png: base64 }
}

async function draw($: EngineInterface, source: string, theme: unknown): Promise<Picture | undefined> {
  const style = styleOf(theme)
  const base = `${await $.env.get('HOME')}/.cache/mermaid-inline/${await hash(JSON.stringify([style, source]))}`
  const cached = await readPicture($, `${base}.png`).catch(() => undefined)
  if (cached) return cached

  // Also creates the directory, which merman does not.
  await $.fs.write(`${base}.mmd`, source)
  const run = await $.process.run(mermanArgs(`${base}.mmd`, `${base}.png`, style), { timeoutMs: 15_000 })
  if (run.exitCode !== 0) {
    $.ui.log(`mermaid: ${run.stderr.trim().slice(0, 300)}`)
    return undefined
  }
  const picture = await readPicture($, `${base}.png`)
  if (!picture) $.ui.log('mermaid: the picture is over 2 MiB, so the source is shown')
  return picture
}

async function pictureOf($: EngineInterface, source: string, theme: unknown): Promise<Picture | undefined> {
  const key = `${theme}\n${source}`
  const shared = pictures.get(key)
  if (shared) {
    const picture = await shared
    // Aborted with the drawing that started it, such as the preview of a streaming reply.
    return picture === 'aborted' ? pictureOf($, source, theme) : picture
  }
  const started = draw($, source, theme).catch(error => {
    pictures.delete(key)
    if (/\baborted\b/.test(String(error))) return 'aborted' as const
    $.ui.log(`mermaid: ${String(error).slice(0, 300)}`)
    return undefined
  })
  pictures.set(key, started)
  const picture = await started
  return picture === 'aborted' ? undefined : picture
}

/** The real cell size. The engine knows none inside tmux, but tmux does. */
async function cellSize($: EngineInterface): Promise<Size> {
  const known = await $.state.get({ plugin: 'engine', key: 'cellPixels' }).catch(() => undefined)
  if (known?.value) return known.value
  const tmux = await $.process
    .run(['tmux', 'display', '-p', '#{client_cell_width} #{client_cell_height}'], { timeoutMs: 2_000 })
    .catch(() => undefined)
  return (tmux?.exitCode === 0 && parseCell(tmux.stdout)) || DEFAULT_CELL
}

export const register: Register = on => {
  on('session.start', async ($, e, next) => {
    await $.command.register({
      name: 'mermaid',
      description: 'Switch mermaid diagrams between pictures and source',
      immediate: true,
    })
    return next(e)
  })

  on('command.run', { command: 'mermaid' }, async $ => {
    await update($, isSource, value => !value)
    await update($, flipped, () => [])
    return {
      text: (await read($, isSource)) ? 'Mermaid diagrams show as source.' : 'Mermaid diagrams show as pictures.',
      isTextDisplayOnly: true,
    }
  })

  on('ui.render', { component: 'CodeBlock', props: { language: 'mermaid' } }, async ($, e, next) => {
    const { Box, Button, Image, Text } = $.ui.resolve(e)
    const isSourceByDefault = await read($, isSource)
    if (!e.props.isClosed) return isSourceByDefault ? next(e) : <Text dimColor>Drawing a diagram…</Text>

    const id = e.requestId
    const flip = () => update($, flipped, ids => (ids.includes(id) ? ids.filter(one => one !== id) : [...ids, id]))
    const withCopy = (block: RenderElement) => (
      <Box flexDirection="column">
        {block}
        <Box>
          <Button
            key="copy"
            label="⧉ copy"
            plain
            dimColor
            onPress={async press => {
              const { isCopied } = await $.ui.copy({ text: e.props.source, surface: press.surface })
              $.ui.toast(isCopied ? 'Copied' : 'Could not copy')
            }}
          />
        </Box>
      </Box>
    )
    if ((await read($, flipped)).includes(id) !== isSourceByDefault) {
      return withCopy(
        <Button key="flip" label="Show the diagram" plain onPress={flip}>
          <Box>
            <Text>{e.props.source}</Text>
          </Box>
        </Button>,
      )
    }

    const theme = (await $.config.list().catch(() => [])).find(row => row.key === 'theme')?.value
    const picture = await pictureOf($, e.props.source, theme)
    if (!picture) return next(e)

    const maxColumns = Math.max(1, (e.viewport?.columns ?? 80) - MARGIN)
    const { columns, rows } = cellsOf(picture, await cellSize($), maxColumns)
    return withCopy(
      <Button key="flip" label="Show the mermaid source" plain onPress={flip}>
        <Box>
          <Image source={{ png: picture.png }} columns={columns} rows={rows} alt="Mermaid diagram (images are off in this terminal)" />
        </Box>
      </Button>,
    )
  })
}
