import { expect, test } from 'claude-code/testing'

import { commitHeredocs, commitSegments, offendingParagraph, optionSources, splitWords, trailerProblem } from '../hooks/register'

const TRAILER = 'Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>'
const HEREDOC_COMMIT = (body: string) => `git commit -m "$(cat <<'EOF'\n${body}\nEOF\n)"`

test('words split as a POSIX shell quotes them', () => {
  expect(splitWords(`git commit -m 'a b' -m "c \\"d\\"" e\\ f`)).toEqual(['git', 'commit', '-m', 'a b', '-m', 'c "d"', 'e f'])
  expect(splitWords(`echo "it's`)).toBeNull()
})

test('only the words of a git commit invocation are read, up to a separator', () => {
  expect(commitSegments('git add x && git commit -m msg ; git log')).toEqual([['commit', '-m', 'msg']])
  expect(commitSegments('/usr/bin/git -C repo commit -am x')).toEqual([['-C', 'repo', 'commit', '-am', 'x']])
  expect(commitSegments('git status')).toEqual([])
})

test('-m and -F values are found in every spelling', () => {
  expect(optionSources(['commit', '-am', 'one', '--message', 'two', '--message=three', '-mfour'])).toEqual([
    { kind: 'm', text: 'one' },
    { kind: 'm', text: 'two' },
    { kind: 'm', text: 'three' },
    { kind: 'm', text: 'four' },
  ])
  expect(optionSources(['commit', '-F', 'msg.txt', '--file=-', '-F-'])).toEqual([{ kind: 'f', path: 'msg.txt' }])
  expect(optionSources(['commit', '-m', "$(cat <<'EOF'"])).toEqual([])
})

test("a heredoc counts only when its << belongs to a git commit", () => {
  expect(commitHeredocs(HEREDOC_COMMIT('feat: x'))).toEqual(['feat: x'])
  expect(commitHeredocs("cat <<EOF > f && git commit -F f\nbody\nEOF")).toEqual([])
})

test('a body paragraph is refused, comments, conflicts and trailers are not', () => {
  expect(offendingParagraph(`feat: x\n\n${TRAILER}`)).toBeUndefined()
  expect(offendingParagraph('feat: x\n\n# note\n\nConflicts:\n\ta.ts\n\nSigned-off-by: A <a@b>')).toBeUndefined()
  expect(offendingParagraph(`feat: x\n\nBecause reasons.\n\n${TRAILER}`)).toBe('Because reasons.')
  expect(offendingParagraph('feat: x\n\nRefs: #12')).toBe('Refs: #12')
})

test('a new commit must end with the trailer and no blank line', () => {
  expect(trailerProblem(`feat: x\n\n${TRAILER}\n`)).toBeUndefined()
  expect(trailerProblem(`feat: x\n\n${TRAILER}\n\n`)).toBe('ends with a blank line after the trailer')
  expect(trailerProblem('feat: x\n')).toBe('does not end with the Co-Authored-By trailer')
})

test('a commit with a body paragraph never runs', async ($, on) => {
  let ran = 0
  on('session.cwd', () => ({ value: '/repo' }) as never)
  on('process.run', () => ({ value: { exitCode: 0, stdout: '', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } }) as never)
  on('tool.call', () => {
    ran++
    return { result: {} } as never
  })

  const refused = await $.tool.call({ tool: 'Bash', command: HEREDOC_COMMIT(`feat: x\n\nExplains it.\n\n${TRAILER}`) })
  expect(JSON.stringify(refused)).toContain('Offending paragraph starts: \\"Explains it.\\"')
  expect(ran).toBe(0)

  // Repeated -m values are paragraphs of one message.
  await $.tool.call({ tool: 'Bash', command: 'git commit -m "feat: x" -m "Explains it."' })
  expect(ran).toBe(0)

  await $.tool.call({ tool: 'Bash', command: `git commit -m "feat: x" -m "${TRAILER}"` })
  expect(ran).toBe(1)
})

test('a -F message is read from the file it names', async ($, on) => {
  let ran = 0
  on('session.cwd', () => ({ value: '/repo' }) as never)
  on('fs.read', (_, e) => (e.path === '/repo/msg.txt' ? { value: 'feat: x\n\nExplains it.\n' } : { deny: 'missing' }) as never)
  on('process.run', () => ({ value: { exitCode: 128, stdout: '', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } }) as never)
  on('tool.call', () => {
    ran++
    return { result: {} } as never
  })

  await $.tool.call({ tool: 'Bash', command: 'git commit -F msg.txt' })
  expect(ran).toBe(0)
  await $.tool.call({ tool: 'Bash', command: 'git commit -F other.txt' })
  expect(ran).toBe(1)
})

test('new commits without the trailer are reported after they are made', async ($, on) => {
  const messages: Record<string, string> = {
    aaa: `tree t\nauthor a\n\nfeat: good\n\n${TRAILER}\n`,
    bbb: 'tree t\nauthor a\n\nfeat: bare\n',
  }
  let heads = ['old']
  on('session.cwd', () => ({ value: '/repo' }) as never)
  on('process.run', (_, e) => {
    const [, , , verb, , sha] = e.argv
    const stdout = verb === 'rev-list' ? heads.join('\n') : messages[sha!] ?? ''
    return { value: { exitCode: 0, stdout, stderr: '', isStdoutTruncated: false, isStderrTruncated: false } } as never
  })
  on('tool.call', () => {
    heads = ['old', 'aaa', 'bbb']
    return { result: {} } as never
  })

  const ran = await $.tool.call({ tool: 'Bash', command: 'git rebase main' })
  const context = (ran as { context?: readonly string[] }).context ?? []
  expect(context.join('\n')).toContain('bbb "feat: bare": does not end with the Co-Authored-By trailer')
  expect(context.join('\n')).not.toContain('aaa')
})

test('other commands run without a git call', async ($, on) => {
  let gitCalls = 0
  on('session.cwd', () => ({ value: '/repo' }) as never)
  on('process.run', () => {
    gitCalls++
    return { value: { exitCode: 0, stdout: '', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } } as never
  })
  on('tool.call', () => ({ result: {} }) as never)

  const ran = await $.tool.call({ tool: 'Bash', command: 'ls' })
  expect(ran).toMatchObject({ result: {} })
  expect(gitCalls).toBe(0)
})
