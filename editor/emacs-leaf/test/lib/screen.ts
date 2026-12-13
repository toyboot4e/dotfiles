// What a terminal shows of Emacs's output, by a headless xterm.js.

import xterm from "@xterm/headless";
import { cols, rows } from "./emacs";

// What a light terminal answers when asked its colors
const colors: Record<number, string> = { 10: "rgb:0000/0000/0000", 11: "rgb:ffff/ffff/ffff" };

export class Screen {
  #term = new xterm.Terminal({ cols, rows, allowProposedApi: true });

  // A real terminal answers Emacs's queries: xterm.js its device attributes, this its colors,
  // which Emacs would otherwise wait `xterm-query-timeout' for
  constructor(reply: (data: string) => void) {
    this.#term.onData(reply);
    for (const [code, color] of Object.entries(colors)) {
      this.#term.parser.registerOscHandler(Number(code), (data) => {
        if (data === "?") reply(`\x1b]${code};${color}\x1b\\`);
        return true;
      });
    }
  }

  write(chunk: Uint8Array): Promise<void> {
    return new Promise((resolve) => this.#term.write(chunk, resolve));
  }

  lines(): string[] {
    const buffer = this.#term.buffer.active;
    return Array.from({ length: rows }, (_, i) => buffer.getLine(i)?.translateToString(true) ?? "");
  }

  shows(text: string): boolean {
    return this.lines().some((line) => line.includes(text));
  }

  dispose() {
    this.#term.dispose();
  }
}
