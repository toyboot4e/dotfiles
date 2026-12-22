#!/usr/bin/env bun
// Writes generated.conf: the key bindings and the tab formats, which are unreadable in tmux's own syntax.
// Plain settings live in tmux.conf. `C-] r` runs this and reloads.

import { writeFileSync } from "node:fs";
import { join } from "node:path";

const out: string[] = [];
const TMUX = "~/dotfiles/tool/tmux";
const AGENT_HOOK = "~/.claude/hooks/tmux-agent.sh";

const quote = (s: string) => (s.includes("'") ? `"${s.replace(/[\\"$]/g, "\\$&")}"` : `'${s}'`);
const section = (title: string) => out.push("", `# ${title}`);

// --------------------------------------------------------------------------------
// Key bindings
// --------------------------------------------------------------------------------

const MODAL = "switch-client -T modal";
const HERE = '-c "#{pane_current_path}"';

/** Binds a modal key that leaves modal mode. */
const once = (key: string, note: string, ...cmds: string[]) =>
  out.push(`bind -N ${quote(note)} -T modal ${quote(key)} ${cmds.join(" \\; ")}`);
/** Binds a modal key that stays in modal mode. */
const stay = (key: string, note: string, ...cmds: string[]) => once(key, note, ...cmds, MODAL);

const popup = (title: string, w: number, h: number, cmd: string) =>
  `display-popup -E -w ${w}% -h ${h}% -T ${quote(` ${title} `)} ${quote(cmd)}`;

section("Entry");
// Only on the first load: `r` skips the plugin loaders, so their bindings must survive a reload
out.push(
  `if -F "#{!=:#{@bindings_loaded},1}" "unbind-key -a"`,
  `set -g @bindings_loaded 1`,
  // Modal mode is the interface; the prefix table only holds plugin keys and this way in
  `set -g prefix 'C-\\'`,
  `bind -T root 'C-]' ${MODAL}`,
  `bind -N 'Enter modal mode' Enter ${MODAL}`,
);

section("Panes");
const directions = [
  { key: "h", name: "left", flag: "-L", step: 12, swap: "previous" },
  { key: "j", name: "down", flag: "-D", step: 3, swap: "next" },
  { key: "k", name: "up", flag: "-U", step: 3, swap: "previous" },
  { key: "l", name: "right", flag: "-R", step: 12, swap: "next" },
];
for (const { key, name, flag, step, swap } of directions) {
  const select = `select-pane ${flag}`;
  stay(key, `Focus pane ${name}`, `if -F "#{window_zoomed_flag}" "${select} ; resize-pane -Z" "${select}"`);
  stay(`C-${key}`, `Resize pane ${name}`, `resize-pane ${flag} ${step}`);
  stay(key.toUpperCase(), `Swap pane with ${swap}`, `swap-pane -t ${swap === "next" ? "+1" : "-1"}`);
}
stay("a", "Split left", `split-window -h ${HERE}`, "swap-pane -t -1", "last-pane");
stay("s", "Split below", `split-window -v ${HERE}`);
stay("d", "Split right", `split-window -h ${HERE}`);
stay("m", "Narrow terminal below", `split-window -v ${HERE} -l 4`, "select-pane -U");
stay("=", "Equalize panes", `run-shell "${TMUX}/bin/tmux_equalize #{window_id}"`);
stay("|", "Equalize pane widths", `run-shell "${TMUX}/bin/tmux_equalize #{window_id} x"`);
stay("z", "Zoom pane", "resize-pane -Z");
stay("o", "Rotate panes", "rotate-window");
stay("!", "Break pane into window", "break-pane");
stay("x", "Kill pane", "kill-pane");

section("Windows");
stay("w", "New window", `new-window -a ${HERE}`);
once("W", "New window (named)", `command-prompt -p '>' -I "new-window -a -c '#{pane_current_path}' -n "`);
stay("[", "Previous window", "select-window -t :-");
stay("]", "Next window", "select-window -t :+");
stay("q", "Move window left", "swap-window -t -1", "select-window -t :-");
stay("e", "Move window right", "swap-window -t +1", "select-window -t :+");
for (let i = 0; i < 9; i++) stay(`${i + 1}`, `Window ${i}`, `select-window -t ${i}`);
stay("X", "Kill window", "kill-window");
once("n", "Rename window", `command-prompt -p 'rename window>' 'rename-window -- "%%%"'`);
stay(
  "B",
  "Name window after branch",
  `run-shell ${quote(
    `b=$(git -C #{q:pane_current_path} branch --show-current 2>/dev/null); ` +
      `if [ -n "$b" ]; then tmux rename-window -t #{window_id} "$b"; else tmux display "not on a branch"; fi`,
  )}`,
);
stay(
  "R",
  "Name window after repo",
  `run-shell ${quote(
    `d=$(git -C #{q:pane_current_path} rev-parse --path-format=absolute --git-common-dir 2>/dev/null); ` +
      `if [ -z "$d" ]; then tmux display "not in a git repo"; ` +
      `else [ "$(basename "$d")" = .git ] && d=$(dirname "$d"); ` +
      `tmux rename-window -t #{window_id} "$(basename "$d" .git)"; fi`,
  )}`,
);
stay("M", "Send windows to session", popup("send windows", 70, 60, `${TMUX}/bin/tmux_send_windows #{window_id}`));
once("f", "Find window (fzf)", `run-shell -b "~/.config/tmux/plugins/tmux-fzf/scripts/window.sh switch"`);

section("Sessions");
stay("C-[", "Previous session", "switch-client -p");
stay("C-]", "Next session", "switch-client -n");
once("Space", "Choose session", "choose-session -Z");
for (const key of ["S", "C-s"]) once(key, "New session", `command-prompt -p '>' -I 'new-session -s '`);
for (const key of ["N", "C-n"]) {
  once(key, "Rename session", `command-prompt -p 'rename session>' 'rename-session -- "%%%"'`);
}

section("Misc");
stay("b", "Toggle status bar", "set -g status");
once("c", "Copy mode", "copy-mode");
stay("p", "Paste buffer", "paste-buffer");
once(":", "Command prompt", "command-prompt -p '>'");
once(
  "r",
  "Reload config",
  `run-shell ${quote(
    `bun ${TMUX}/gen.ts 2>&1 && tmux source-file ${TMUX}/tmux.conf && tmux display "config reloaded (plugins skipped)"`,
  )}`,
);
stay(
  "?",
  "Show key bindings",
  popup("modal keys", 70, 80, `tmux list-keys -N -P 'C-] ' -T modal | fzf --reverse --no-sort --prompt 'modal> '`),
);
once("Escape", "Exit modal mode", "switch-client -T root");

// --------------------------------------------------------------------------------
// Tabs
// --------------------------------------------------------------------------------

const set = (name: string, value: string) => out.push(`set -g ${name} ${quote(value)}`);
const setw = (name: string, value: string) => out.push(`setw -g ${name} ${quote(value)}`);

const cond = (test: string, yes: string, no = "") => `#{?${test},${yes},${no}}`;
const eq = (a: string, b: string) => `#{==:${a},${b}}`;
/** Escapes the commas, so a style only works inside cond(). */
const style = (...attrs: string[]) => `#[${attrs.join("#,")}]`;
const tab = (color: string, ...attrs: string[]) => style(`fg=${color}`, "bg=default", ...attrs, "reverse");
const expand = (option: string) => `#{E:${option}}`;

const red = "#d9534f";
const mint = "#1fb5a8";
const lavender = "#9b86d9";
const grey = "#888888";
const green = "#469c76";
const pastelGreen = "#9fd8bc";
const darkGreen = "#1e4a36";
const yellow = "#ccaa00";

// Claude Code agents set the pane option @agent (tool/claude/hooks/tmux-agent.sh)
const marks = { busy: "●", done: "✓", wait: "!" };
const zoomed = "window_zoomed_flag";
const any = (state: keyof typeof marks) => `#{m:*${state}*,${expand("@agent_states")}}`;

section("Tabs");
// One mark per agent pane, grouped by state (●●✓!)
set(
  "@agent_marks",
  Object.entries(marks)
    .map(([state, mark]) => `#{P:${cond(eq("#{@agent}", state), mark)}}`)
    .join(""),
);
set("@agent_states", "#{P:#{@agent} }");
setw(
  "window-status-format",
  cond(any("wait"), tab(red, "bold"), cond(any("done"), tab(mint, "bold"), cond(any("busy"), tab(lavender), tab(grey)))) +
    `▓▒░ ${cond(expand("@agent_marks"), `${expand("@agent_marks")} `)}#I:#W ░▒▓`,
);

const current = style("bg=default", `fg=${green}`, "reverse");
set(
  "@cur_style",
  cond(any("busy"), tab(pastelGreen), cond(zoomed, style(`fg=${yellow}`, "reverse"), current)) +
    cond(zoomed, style("italics")),
);
// Light text on pastel green is unreadable, so a working tab gets dark ink
set("@cur_ink", cond(any("busy"), style("noreverse", `fg=${darkGreen}`, `bg=${pastelGreen}`)));
const currentMarks = `${style("noitalics")}${expand("@agent_marks")} ${cond(zoomed, style("italics"))}`;
setw(
  "window-status-current-format",
  `${expand("@cur_style")}▓▒░${expand("@cur_ink")} ${cond(expand("@agent_marks"), currentMarks)}#I:#W ${expand("@cur_style")}░▒▓`,
);

// The session name turns yellow in modal mode
const inModal = eq("#{client_key_table}", "modal");
set("status-right", `${cond(inModal, style("bg=default", `fg=${yellow}`, "reverse"), current)}▓▒░ #S ░▒▓`);

section("Agents");
// Visiting a window, or focusing the terminal on one, acknowledges its finished/waiting agents
for (const hook of ["session-window-changed", "client-session-changed", "client-focus-in"]) {
  out.push(`set-hook -g ${hook} 'run-shell -b "${AGENT_HOOK} ack #{window_id}"'`);
}

const header = "# Generated by gen.ts. Do not edit: change gen.ts, then reload with `C-] r`.";
writeFileSync(join(import.meta.dir, "generated.conf"), [header, ...out, ""].join("\n"));
