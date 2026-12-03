# fish

## Plugins

Plugins are installed by home-manager (`nix/home-manager/programs/fish`). It generates `~/.config/fish/config.fish` to source this directory's `config.fish`.

- [bass](https://github.com/edc/bass)
- [foreign-env](https://github.com/oh-my-fish/plugin-foreign-env)
- [fzf.fish](https://github.com/PatrickF1/fzf.fish)
- [fish-ghq](https://github.com/decors/fish-ghq)

## Key bindings

| Key     | Action                                                                  | Source              |
|---------|-------------------------------------------------------------------------|---------------------|
| `C-g`   | Jump to a ghq repository (worktrees under `<repo>-ws/` included)        | fish-ghq            |
| `C-v`   | Jump to a worktree of the current repository                            | `functions/wt.fish` |
| `C-x`   | Search git log                                                          | fzf.fish            |
| `C-s`   | Search git status                                                       | fzf.fish            |
| `C-o`   | Search directories                                                      | fzf.fish            |
| `C-t`   | Search files                                                            | fzf                 |
| `C-r`   | Search history                                                          | fzf                 |
| `Tab`   | Complete with fzf when ambiguous; expands `:/path` to `<git root>/path` | `root_comp.fish`    |
| `S-Tab` | Complete with fzf                                                       | fzf                 |

`wt <branch> [base]` creates a worktree at `<repo>-ws/<branch>` beside the main checkout and moves into it.

## Path

Add to PATH permanently:

```sh
$ fish_add_path -U ~/dev/bash/toy-scripts
```

