declare module 'claude-code' {
  interface PluginState {
    'mermaid-inline': { isSource: boolean; flipped: readonly string[] }
  }
}
