# nix-darwin entries only for `fr`, on top of `nix/nix-darwin`
{
  # local.nix is tracked as `{ }` with skip-worktree so local edits stay uncommitted
  # while the flake still sees them; undo with `git update-index --no-skip-worktree`.
  imports = [ ./local.nix ];

  homebrew = {
    # WARNING: It deletes homebrew packages not installed via Nix
    onActivation.cleanup = "uninstall";
    taps = [ ];
    brews = [
      "ghcup"
    ];
    casks = [
      "claude"
      "gimp"
    ];
  };
}
