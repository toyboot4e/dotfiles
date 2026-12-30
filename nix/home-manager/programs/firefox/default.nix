{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.programs.firefox;
  profile = "default";
  addons = inputs.firefox-addons.packages.${pkgs.stdenv.hostPlatform.system};
  inherit (inputs.firefox-addons.lib.${pkgs.stdenv.hostPlatform.system}) buildFirefoxXpiAddon;
  markdown-lens = buildFirefoxXpiAddon {
    pname = "markdown-lens";
    version = "0.2.7";
    addonId = "markdown-lens@ebal";
    url = "https://addons.mozilla.org/firefox/downloads/file/5322282/markdown_lens-0.2.7.xpi";
    sha256 = "78cf325efb56113e9c93698cc9279363a9ff69bb48fc163f9d537d8e0dfd0012";
    meta = {
      homepage = "https://github.com/ebal/MarkdownLens";
      description = "Render local and plain-text Markdown files as HTML, fully offline";
      license = lib.licenses.mit;
      platforms = lib.platforms.all;
    };
  };
  violentmonkeyStorage = import ./violentmonkey.nix { inherit lib; };
in
{
  programs.firefox = {
    enable = true;
    # Installed as a Homebrew cask: macOS 27 denies the unsigned nixpkgs build access
    # to the default datadir, surfacing as "A copy of Firefox is already open"
    # https://github.com/NixOS/nixpkgs/issues/535123
    package = null;
    profiles.${profile} = {
      id = 0;
      isDefault = true;
      settings = {
        "toolkit.legacyUserProfileCustomizations.stylesheets" = true;
        "extensions.autoDisableScopes" = 0;
        "sidebar.position_start" = false;
      };
      extensions = {
        packages = with addons; [
          bitwarden
          markdown-lens
          tree-style-tab
          vimium
          violentmonkey
        ];
        # Seeds storage.local only once per profile; Firefox migrates it into IndexedDB.
        # Vimium reads storage.sync, so restore ../../../../browser/firefox/vimium-options.json
        # from its options page instead. `just firefox-pull` refreshes both from the live profile.
        settings."treestyletab@piro.sakura.ne.jp" = {
          force = true;
          settings = builtins.fromJSON (builtins.readFile ../../../../browser/firefox/tst-settings.json) // {
            # Device-local in TST, so absent from the storage.sync data `just firefox-pull` reads
            sidebarPosition = 1;
            style = "photon";
            # Left unversioned so TST's migration moves this into its base64 chunkedUserStyleRules
            userStyleRules = builtins.readFile ../../../../browser/firefox/chrome/tree_style_tab.css;
          };
        };
        # Every activation resets Violentmonkey to exactly these scripts, dropping ones added by hand.
        # Quit Firefox first, as it holds the storage in memory and writes it back.
        settings."{aecec67f-0d10-4fa7-b7c7-609a2db280cf}" = {
          force = true;
          settings = violentmonkeyStorage [
            ../../../../browser/userscripts/github-save-keep-editing.user.js
            # https://greasyfork.org/scripts/369954-ac-predictor/versions
            (builtins.fetchurl {
              url = "https://update.greasyfork.org/scripts/369954/1692134/ac-predictor.user.js";
              sha256 = "sha256-oqaZEZ1QiN7uEa50v3hvEgYjP5DH7zxm1nZoGKCenDw=";
            })
          ];
        };
      };
    };
  };

  # Without it Firefox picks the profile from installs.ini (keyed by app path) and
  # tries to write an [Install<hash>] section into HM's read-only profiles.ini
  launchd.agents.firefox-legacy-profiles = {
    enable = true;
    config = {
      ProgramArguments = [
        "/bin/launchctl"
        "setenv"
        "MOZ_LEGACY_PROFILES"
        "1"
      ];
      RunAtLoad = true;
    };
  };

  # Out-of-store so CSS edits apply on Firefox restart without `switch`
  home.file."${cfg.profilesPath}/${profile}/chrome".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/dotfiles/browser/firefox/chrome";
}
