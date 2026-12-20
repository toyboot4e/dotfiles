declare module 'claude-code' {
  interface PluginState {
    'tool-calls': { unfolded: readonly string[]; openGroups: readonly string[]; openCalls: readonly string[] }
  }
}
