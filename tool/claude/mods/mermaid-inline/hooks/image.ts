export type Size = { width: number; height: number }

const SCALE = 2
const MAX_ROWS = 40
const MAX_BYTES = 2 * 1024 * 1024
const IEND = [0x49, 0x45, 0x4e, 0x44, 0xae, 0x42, 0x60, 0x82]

// Used where neither the terminal nor tmux reports the size of a cell.
export const DEFAULT_CELL: Size = { width: 8, height: 17 }

/** The mermaid theme and background that suit a Claude Code theme. */
export function styleOf(theme: unknown): { theme: string; background: string } {
  if (typeof theme === 'string' && theme.startsWith('dark')) return { theme: 'dark', background: 'transparent' }
  if (typeof theme === 'string' && theme.startsWith('light')) return { theme: 'default', background: 'transparent' }
  return { theme: 'default', background: 'white' }
}

export function mmdcArgs(input: string, output: string, config: string, style: { theme: string; background: string }): string[] {
  return ['mmdc', '-q', '-i', input, '-o', output, '-p', config, '-t', style.theme, '-b', style.background, '-s', String(SCALE)]
}

/** The pixel size of a PNG, or undefined if it is cut short or too big to draw. */
export function pngSize(bytes: Uint8Array): Size | undefined {
  if (bytes.length < 33 || bytes.length > MAX_BYTES) return undefined
  if (!IEND.every((byte, i) => bytes[bytes.length - IEND.length + i] === byte)) return undefined
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  return { width: view.getUint32(16), height: view.getUint32(20) }
}

/** Parses tmux's "<width> <height>" of a cell. */
export function parseCell(text: string): Size | undefined {
  const [width, height] = text.trim().split(' ').map(Number)
  return width && height ? { width, height } : undefined
}

/**
 * The cells a picture takes: mermaid's 16px labels at about the size of the
 * terminal's text, shrunk to fit and in proportion to the real cell.
 */
export function cellsOf(png: Size, cell: Size, maxColumns: number): { columns: number; rows: number } {
  const rowsPerColumn = (png.height / png.width) * (cell.width / cell.height)
  const columns = Math.max(1, Math.floor(Math.min(maxColumns, 255, png.width / SCALE / DEFAULT_CELL.width, MAX_ROWS / rowsPerColumn)))
  return { columns, rows: Math.min(MAX_ROWS, Math.max(1, Math.round(columns * rowsPerColumn))) }
}
