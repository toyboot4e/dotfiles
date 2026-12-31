#!/usr/bin/env bun
// The key bindings and tab formats, as data. Running this renders them to generated.conf, which tmux.conf sources.
// Plain settings live in tmux.conf. `C-] r` runs this and reloads.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { darkGreen, green, grey, lavender, mint, pastelGreen, red, yellow } from "./palette";

const bin = "~/dotfiles/tool/tmux/bin";
const fzfWindow = "~/.config/tmux/plugins/tmux-fzf/scripts/window.sh";
const here = '-c "#{pane_current_path}"';

// Claude Code agents set the pane option @agent (tool/claude/hooks/tmux-agent.sh)
const busy = anyPane("busy");
const done = anyPane("done");
const wait = anyPane("wait");
// One mark per agent pane, grouped by state (●●✓!)
const marks = eachPane("busy", "●") + eachPane("done", "✓") + eachPane("wait", "!");

const zoomed = "window_zoomed_flag";
const inModalMode = "#{==:#{client_key_table},modal}";
const otherwise = "otherwise";
const sidebarWidth = "#{P:#{?@wt_sidebar,#{pane_width},}}";
// What the worktree sidebar leaves of the screen
const besideSidebar = `#{e|-:#{client_width},${match([zoomed, "0"], [sidebarWidth, sidebarWidth], [otherwise, "0"])}}`;
// Three quarters of that, centered on it
const wide = `-x "#{e|/:${besideSidebar},8}" -w "#{e|/:#{e|*:${besideSidebar},3},4}"`;

const config: Config = {
  // Modal mode is the interface; the prefix table only holds plugin keys and a way in
  prefix: "C-\\",
  enterModal: { root: "C-]", prefix: "Enter" },

  // Modal mode stays on after these keys
  modalKeys: {
    // Panes
    h: ["Focus pane left", focus("-L")],
    j: ["Focus pane down", focus("-D")],
    k: ["Focus pane up", focus("-U")],
    l: ["Focus pane right", focus("-R")],
    H: ["Swap pane with previous", "swap-pane -t -1"],
    J: ["Swap pane with next", "swap-pane -t +1"],
    K: ["Swap pane with previous", "swap-pane -t -1"],
    L: ["Swap pane with next", "swap-pane -t +1"],
    "C-h": ["Narrow pane", ...resize("x", -12)],
    "C-j": ["Heighten pane", ...resize("y", 3)],
    "C-k": ["Shorten pane", ...resize("y", -3)],
    "C-l": ["Widen pane", ...resize("x", 12)],
    a: ["Split left", `split-window -h ${here}`, "swap-pane -t -1", "last-pane"],
    s: ["Split below", `split-window -v ${here}`],
    d: ["Split right", `split-window -h ${here}`],
    m: ["Narrow terminal below", `split-window -v ${here} -l 4`, "select-pane -U"],
    "=": ["Equalize panes", run(`${bin}/tmux_equalize #{window_id}`)],
    "|": ["Equalize pane widths", run(`${bin}/tmux_equalize #{window_id} x`)],
    z: ["Zoom pane", zoom()],
    o: ["Rotate panes", "rotate-window"],
    "!": ["Break pane into window", "break-pane"],
    x: ["Kill pane", "kill-pane"],

    // Windows
    w: ["New window", `new-window -a ${here}`],
    "[": ["Previous window", "select-window -t :-"],
    "]": ["Next window", "select-window -t :+"],
    q: ["Move window left", "swap-window -t -1", "select-window -t :-"],
    e: ["Move window right", "swap-window -t +1", "select-window -t :+"],
    1: ["Window 0", "select-window -t 0"],
    2: ["Window 1", "select-window -t 1"],
    3: ["Window 2", "select-window -t 2"],
    4: ["Window 3", "select-window -t 3"],
    5: ["Window 4", "select-window -t 4"],
    6: ["Window 5", "select-window -t 5"],
    7: ["Window 6", "select-window -t 6"],
    8: ["Window 7", "select-window -t 7"],
    9: ["Window 8", "select-window -t 8"],
    B: ["Name window after branch", run(`${bin}/tmux_name_window branch #{window_id} #{q:pane_current_path}`)],
    R: ["Name window after repo", run(`${bin}/tmux_name_window repo #{window_id} #{q:pane_current_path}`)],
    M: ["Send windows to session", popup("send windows", "70%", "60%", `${bin}/tmux_send_windows #{window_id}`)],
    X: ["Kill window", "kill-window"],

    // Sessions
    "C-[": ["Previous session", "switch-client -p"],
    "C-]": ["Next session", "switch-client -n"],

    // Misc
    b: ["Toggle status bar", "set -g status"],
    T: ["Toggle pane titles", 'set -gF pane-border-status "#{?#{==:#{pane-border-status},off},top,off}"'],
    t: ["Toggle worktree sidebar", 'set -gF @wt_sidebar_on "#{?@wt_sidebar_on,,1}"', "wait-for -S wt-sidebar"],
    p: ["Paste buffer", "paste-buffer"],
    y: ["Save layout", run("#{@resurrect-save-script-path}")],
    Y: ["Restore layout", run("#{@resurrect-restore-script-path}")],
    "?": [
      "Show key bindings",
      popup("modal keys", "70%", "80%", "tmux list-keys -N -P 'C-] ' -T modal | fzf --reverse --no-sort --prompt 'modal> '"),
    ],
  },

  // Modal mode ends with these keys, most of which open something to type in
  modalExitKeys: {
    W: ["New window (named)", `command-prompt -p '>' -I "new-window -a -c '#{pane_current_path}' -n "`],
    n: ["Rename window", `command-prompt -p 'rename window>' 'rename-window -- "%%%"'`],
    f: ["Find window (fzf)", `run-shell -b "${fzfWindow} switch"`],
    S: ["New session", "command-prompt -p '>' -I 'new-session -s '"],
    "C-s": ["New session", "command-prompt -p '>' -I 'new-session -s '"],
    N: ["Rename session", `command-prompt -p 'rename session>' 'rename-session -- "%%%"'`],
    "C-n": ["Rename session", `command-prompt -p 'rename session>' 'rename-session -- "%%%"'`],
    // run-shell -C fills in the formats, which display-popup leaves alone.
    // perf: several arguments run without the shell, and fish takes 50 ms to start
    g: [
      "Go to worktree",
      `run-shell -C 'display-popup -E -d ~ ${wide} -h 70% -T " worktrees " ~/dotfiles/bin/wt/pick.sh "#{client_name}" "#{window_id}" "#{@wt_sidebar_pid}" "#{@wt_pick_rows}"'`,
    ],
    Space: ["Choose session", "choose-session -Z"],
    c: ["Copy mode", "copy-mode"],
    ":": ["Command prompt", "command-prompt -p '>'"],
    r: [
      "Reload config",
      run(
        "bun ~/dotfiles/tool/tmux/gen.ts 2>&1",
        "tmux source-file ~/dotfiles/tool/tmux/tmux.conf",
        'tmux display "config reloaded (plugins skipped)"',
      ),
    ],
    Escape: ["Exit modal mode", "switch-client -T root"],
  },

  // Sent by the terminal for Cmd keys (terminal/ghostty/config), and work in any mode
  terminalKeys: { "\\e[900~": "g", "\\e[901~": "t" },

  // The daemon of the worktree sidebar and picker
  startup: "~/dotfiles/bin/wt-sidebar start",

  options: {
    "window-status-format": [
      match([wait, tab(red, "bold")], [done, tab(mint, "bold")], [busy, tab(lavender)], [otherwise, tab(grey)]),
      "▓▒░ ",
      match([marks, `${marks} `]),
      "#I:#W ░▒▓",
    ],
    "window-status-current-format": [
      currentTab(),
      "▓▒░",
      // Light text on pastel green is unreadable, so a working tab gets dark ink
      match([busy, style("noreverse", `fg=${darkGreen}`, `bg=${pastelGreen}`)]),
      " ",
      match([marks, `${style("noitalics")}${marks} ${match([zoomed, style("italics")])}`]),
      "#I:#W ",
      currentTab(),
      "░▒▓",
    ],
    "status-right": [match([inModalMode, tab(yellow)], [otherwise, tab(green)]), "▓▒░ #S ░▒▓"],
  },

  // Visiting a window, or focusing the terminal on one, acknowledges its finished/waiting agents
  hooks: {
    "session-window-changed": "~/.claude/hooks/tmux-agent.sh ack #{window_id}",
    "client-session-changed": "~/.claude/hooks/tmux-agent.sh ack #{window_id}",
    "client-focus-in": "~/.claude/hooks/tmux-agent.sh ack #{window_id}",
  },
};

function currentTab() {
  return (
    match([busy, tab(pastelGreen)], [zoomed, tab(yellow)], [otherwise, tab(green)]) + match([zoomed, style("italics")])
  );
}

writeFileSync(join(import.meta.dir, "generated.conf"), render(config));

// --------------------------------------------------------------------------------
// Commands
// --------------------------------------------------------------------------------

/**
 * Removes the title bar of the zoomed pane before unzooming. The hook in tmux.conf, which adds it, only removes it
 * afterwards, which resizes the other panes twice, so that their content jumps by a row and back.
 */
function zoom() {
  return `if -F "#{window_zoomed_flag}" "set -wu pane-border-status ; resize-pane -Z" "resize-pane -Z"`;
}

/** Keeps the zoom when moving out of a zoomed pane. */
function focus(direction: string) {
  const select = `select-pane ${direction}`;
  return `if -F "#{window_zoomed_flag}" "${select} ; resize-pane -Z" "${select}"`;
}

/**
 * Grows or shrinks the pane, whichever of its borders has to move. `resize-pane -L/-D/-U/-R` moves a border instead,
 * so the same key would grow a pane but shrink the last one of a row or column.
 */
function resize(axis: "x" | "y", delta: number) {
  const size = axis === "x" ? "pane_width" : "pane_height";
  const target =
    delta > 0
      ? `#{e|+:#{${size}},${delta}}`
      : match([`#{e|>:#{${size}},${-delta}}`, `#{e|-:#{${size}},${-delta}}`], [otherwise, "1"]);
  // A zoomed pane reports the size of the window, so unzoom before reading it
  const unzoom = 'if -F "#{window_zoomed_flag}" "set -wu pane-border-status ; resize-pane -Z"';
  return [unzoom, `run-shell -C 'resize-pane -${axis} "${target}"'`] as const;
}

function run(...shell: string[]) {
  return `run-shell ${quote(shell.join(" && "))}`;
}

// In ~, as the mise shims print warnings about the project of the current directory, such as a missing .venv
function popup(title: string, width: string, height: string, shell: string) {
  return `display-popup -E -d ~ -w ${width} -h ${height} -T ${quote(` ${title} `)} ${quote(shell)}`;
}

// --------------------------------------------------------------------------------
// Formats
// --------------------------------------------------------------------------------

function anyPane(state: string) {
  return `#{m:*${state}*,#{P:#{@agent} }}`;
}

function eachPane(state: string, mark: string) {
  return `#{P:#{?#{==:#{@agent},${state}},${mark},}}`;
}

/** The value of the first case whose condition holds, else nothing. */
function match(...cases: [condition: string, value: string][]): string {
  return cases.reduceRight(
    (rest, [condition, value]) => (condition === otherwise ? value : `#{?${condition},${value},${rest}}`),
    "",
  );
}

/** Escapes its commas for match(), so it only works inside one. */
function style(...attributes: string[]) {
  return `#[${attributes.join("#,")}]`;
}

function tab(color: string, ...attributes: string[]) {
  return style(`fg=${color}`, "bg=default", ...attributes, "reverse");
}

// --------------------------------------------------------------------------------
// Rendering
// --------------------------------------------------------------------------------

type Keys = Record<string, [note: string, ...commands: string[]]>;

type Config = {
  prefix: string;
  enterModal: { root: string; prefix: string };
  modalKeys: Keys;
  modalExitKeys: Keys;
  /** Escape sequences and the modal key each stands for */
  terminalKeys: Record<string, string>;
  startup: string;
  options: Record<string, string[]>;
  hooks: Record<string, string>;
};

function quote(s: string) {
  return s.includes("'") ? `"${s.replace(/[\\"$]/g, "\\$&")}"` : `'${s}'`;
}

function render(c: Config) {
  const modal = "switch-client -T modal";
  const bind = (keys: Keys, ...after: string[]) =>
    Object.entries(keys).map(
      ([key, [note, ...commands]]) =>
        `bind -N ${quote(note)} -T modal ${quote(key)} ${[...commands, ...after].join(" \\; ")}`,
    );
  return [
    "# Generated by gen.ts. Do not edit: change gen.ts, then reload with `C-] r`.",
    "",
    // Only on the first load: `C-] r` skips the plugin loaders, so their bindings must survive a reload
    'if -F "#{!=:#{@bindings_loaded},1}" "unbind-key -a"',
    "set -g @bindings_loaded 1",
    `set -g prefix ${quote(c.prefix)}`,
    `bind -T root ${quote(c.enterModal.root)} ${modal}`,
    `bind -N 'Enter modal mode' ${quote(c.enterModal.prefix)} ${modal}`,
    "",
    ...bind(c.modalKeys, modal),
    "",
    ...bind(c.modalExitKeys),
    "",
    ...Object.entries(c.terminalKeys).flatMap(([sequence, key], i) => {
      const [note, ...commands] = c.modalKeys[key] ?? c.modalExitKeys[key];
      return [
        `set -s user-keys[${i}] "${sequence}"`,
        `bind -N ${quote(note)} -T root User${i} ${commands.join(" \\; ")}`,
      ];
    }),
    "",
    ...Object.entries(c.options).map(([name, parts]) => `set -g ${name} ${quote(parts.join(""))}`),
    "",
    ...Object.entries(c.hooks).map(([name, shell]) => `set-hook -g ${name} ${quote(`run-shell -b "${shell}"`)}`),
    "",
    `run-shell -b ${quote(c.startup)}`,
    "",
  ].join("\n");
}
