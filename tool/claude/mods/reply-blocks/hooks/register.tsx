import type { EngineInterface, Register, RenderElement, ThemeKey } from 'claude-code'

import { blocksOf, mergeFences, tableWidth, type Alert } from './markdown'

type Elements = Pick<ReturnType<EngineInterface['ui']['resolve']>, 'Box' | 'Button' | 'Markdown' | 'Text'>

const INDENT = 2
const COPY_LABEL = '⧉ copy'
const COPY_GAP = 2

const ALERT_LOOK: Record<Alert, { color: ThemeKey; title: string }> = {
  note: { color: 'suggestion', title: 'ⓘ Note' },
  tip: { color: 'success', title: '✦ Tip' },
  important: { color: 'autoAccept', title: '❢ Important' },
  warning: { color: 'warning', title: '⚠ Warning' },
  caution: { color: 'error', title: '⊘ Caution' },
}

function copyButton($: EngineInterface, { Button }: Elements, key: string, source: string): RenderElement {
  return (
    <Button
      key={`copy:${key}`}
      label={COPY_LABEL}
      plain
      dimColor
      onPress={async press => {
        const { isCopied } = await $.ui.copy({ text: source, surface: press.surface })
        $.ui.toast(isCopied ? 'Copied' : 'Could not copy')
      }}
    />
  )
}

/** The block with a copy button beside its first line, as prose may sit right above it. */
function withCopyBeside($: EngineInterface, elements: Elements, key: string, block: RenderElement, source: string): RenderElement {
  const { Box } = elements
  return (
    <Box key={key} alignItems="flex-start">
      {block}
      <Box marginLeft={COPY_GAP} flexShrink={0}>
        {copyButton($, elements, key, source)}
      </Box>
    </Box>
  )
}

/** The block with a copy button on a row of its own under it, so a mouse selection of the lines leaves the label out. */
function withCopyBelow($: EngineInterface, elements: Elements, key: string, block: RenderElement, source: string): RenderElement {
  const { Box } = elements
  return (
    <Box key={key} flexDirection="column">
      {block}
      <Box>{copyButton($, elements, key, source)}</Box>
    </Box>
  )
}

/** The block with a copy button at its right edge, on the empty line above it. */
function withCopyAbove($: EngineInterface, elements: Elements, key: string, block: RenderElement, source: string): RenderElement {
  const { Box } = elements
  return (
    <Box key={key} flexDirection="column">
      {block}
      <Box position="absolute" top={-1} right={0}>
        {copyButton($, elements, key, source)}
      </Box>
    </Box>
  )
}

function drawAlert({ Box, Markdown, Text }: Elements, alert: Alert, text: string): RenderElement {
  const { color, title } = ALERT_LOOK[alert]
  return (
    <Box flexDirection="column" borderStyle="round" borderColor={color} paddingX={1}>
      <Text color={color} bold>
        {title}
      </Text>
      {text ? <Markdown text={text} /> : null}
    </Box>
  )
}

export const register: Register = on => {
  on('ui.render', { component: 'CodeBlock' }, async ($, e, next) => {
    const block = await next(e)
    return e.props.isClosed ? withCopyBelow($, $.ui.resolve(e), 'code', block, e.props.source) : block
  })

  on('ui.render', { component: 'AssistantMessage', surface: 'terminal' }, async ($, e, next) => {
    if (e.props.isSummary) return next(e)
    // One button for back-to-back fences, as Claude often splits commands meant to run together.
    const text = mergeFences(e.props.text)
    const blocks = blocksOf(text)
    if (blocks.every(block => block.kind === 'prose')) return next(text === e.props.text ? e : { ...e, props: { ...e.props, text } })

    const elements = $.ui.resolve(e)
    const { Box, Markdown, Text } = elements
    const bullet = (await $.env.get('HOME'))?.startsWith('/Users/') ? '⏺' : '●'
    const drawn: RenderElement[] = []
    for (const [i, block] of blocks.entries()) {
      const isFirstOfReply = e.props.isFirstOfReply && i === 0
      if (block.kind !== 'prose') {
        drawn.push(
          <Box key={`b${i}`} marginTop={1}>
            <Box width={INDENT} flexShrink={0}>
              <Text>{isFirstOfReply ? bullet : ' '}</Text>
            </Box>
            {block.kind === 'alert'
              ? drawAlert(elements, block.alert, block.text)
              : // `Markdown` sizes a table to the terminal, not its box, so one too wide to leave room beside it wraps.
                tableWidth(block.text) + COPY_GAP + COPY_LABEL.length + INDENT <= (e.viewport?.columns ?? 80)
                ? withCopyBeside($, elements, `b${i}`, <Markdown text={block.text} />, block.text)
                : withCopyAbove($, elements, `b${i}`, <Markdown text={block.text} />, block.text)}
          </Box>,
        )
        continue
      }
      // Claude Code draws each piece as a reply of its own, so its fences still reach `CodeBlock`.
      const piece = await next({ ...e, props: { ...e.props, text: block.text, isFirstOfReply } })
      // The first piece has the bullet there.
      drawn.push(
        <Box key={`b${i}`} marginLeft={isFirstOfReply ? 0 : INDENT}>
          {piece}
        </Box>,
      )
    }
    return <Box flexDirection="column">{drawn}</Box>
  })
}
