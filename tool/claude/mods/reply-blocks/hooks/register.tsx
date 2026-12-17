import type { EngineInterface, Register, RenderElement, ThemeKey } from 'claude-code'

import { blocksOf, type Alert } from './markdown'

type Elements = Pick<ReturnType<EngineInterface['ui']['resolve']>, 'Box' | 'Button' | 'Markdown' | 'Text'>

const INDENT = 2

const ALERT_LOOK: Record<Alert, { color: ThemeKey; title: string }> = {
  note: { color: 'suggestion', title: 'ⓘ Note' },
  tip: { color: 'success', title: '✦ Tip' },
  important: { color: 'autoAccept', title: '❢ Important' },
  warning: { color: 'warning', title: '⚠ Warning' },
  caution: { color: 'error', title: '⊘ Caution' },
}

/** The block with a copy button at its right, on the empty line above it. */
function withCopy($: EngineInterface, { Box, Button }: Elements, key: string, block: RenderElement, source: string, top: number): RenderElement {
  return (
    <Box key={key} flexDirection="column">
      {block}
      <Box position="absolute" top={top} right={0}>
        <Button
          key={`copy:${key}`}
          label="⧉ copy"
          plain
          dimColor
          onPress={async press => {
            const { isCopied } = await $.ui.copy({ text: source, surface: press.surface })
            $.ui.toast(isCopied ? 'Copied' : 'Could not copy')
          }}
        />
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
    return e.props.isClosed ? withCopy($, $.ui.resolve(e), 'code', block, e.props.source, -1) : block
  })

  on('ui.render', { component: 'AssistantMessage', surface: 'terminal' }, async ($, e, next) => {
    const blocks = e.props.isSummary ? [] : blocksOf(e.props.text)
    if (blocks.every(block => block.kind === 'prose')) return next(e)

    const elements = $.ui.resolve(e)
    const { Box, Text } = elements
    const bullet = (await $.env.get('HOME'))?.startsWith('/Users/') ? '⏺' : '●'
    const drawn: RenderElement[] = []
    for (const [i, block] of blocks.entries()) {
      const isFirstOfReply = e.props.isFirstOfReply && i === 0
      if (block.kind === 'alert') {
        drawn.push(
          <Box key={`b${i}`} marginTop={1}>
            <Box width={INDENT} flexShrink={0}>
              <Text>{isFirstOfReply ? bullet : ' '}</Text>
            </Box>
            {drawAlert(elements, block.alert, block.text)}
          </Box>,
        )
        continue
      }
      // Claude Code draws each piece as a reply of its own, so its fences still reach `CodeBlock`.
      const piece = await next({ ...e, props: { ...e.props, text: block.text, isFirstOfReply } })
      // The first piece has the bullet there.
      const indented = <Box marginLeft={isFirstOfReply ? 0 : INDENT}>{piece}</Box>
      drawn.push(block.kind === 'table' ? withCopy($, elements, `b${i}`, indented, block.text, isFirstOfReply ? -1 : 0) : <Box key={`b${i}`}>{indented}</Box>)
    }
    return <Box flexDirection="column">{drawn}</Box>
  })
}
