declare module 'claude-code' {
  interface PluginState {
    'bash-diff-fold': { unfolded: readonly string[] }
  }
}
