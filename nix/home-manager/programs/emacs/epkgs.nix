# Emacs packages that the init.org parser does not pick up: `:ensure nil` blocks and packages
# used without a block
{ pkgs, sources }:
epkgs:
let
  fromSource =
    {
      pname,
      src,
      files ? null,
      packageRequires ? [ ],
      patches ? [ ],
    }:
    epkgs.melpaBuild {
      inherit
        pname
        files
        packageRequires
        patches
        ;
      inherit (sources."emacs-${src}") src;
      version = "0-unstable-${sources."emacs-${src}".date}";
    };
in
[
  epkgs.ox-qmd
  epkgs.ox-typst
  # Preloaded by the lsp-mode setup without a block of their own
  epkgs.treemacs
  epkgs.lsp-treemacs

  (fromSource {
    pname = "lsp-biome";
    src = "lsp-biome";
    packageRequires = [ epkgs.lsp-mode ];
  })
  (fromSource {
    pname = "kitty-graphics";
    src = "kitty-graphics";
    patches = [
      ./patches/kitty-graphics-draw-cells-in-emacs.patch
      ./patches/kitty-graphics-inline-latex.patch
      ./patches/kitty-graphics-latex-resolution.patch
      ./patches/kitty-graphics-latex-preview-like-org.patch
      ./patches/kitty-graphics-latex-baseline.patch
      ./patches/kitty-graphics-keep-window-start-on-resize.patch
      ./patches/kitty-graphics-latex-terminal-options.patch
      ./patches/kitty-graphics-latex-async.patch
      ./patches/kitty-graphics-png-size.patch
      ./patches/kitty-graphics-latex-embolden.patch
      ./patches/kitty-graphics-place-on-resend.patch
      ./patches/kitty-graphics-keep-window-start-across-zoom.patch
      ./patches/kitty-graphics-scroll-over-images.patch
      ./patches/kitty-graphics-org-attr-width.patch
      ./patches/kitty-graphics-id-per-size.patch
      ./patches/kitty-graphics-probe-keep-line.patch
      ./patches/kitty-graphics-crop-at-window-edge.patch
      ./patches/kitty-graphics-org-video.patch
      ./patches/kitty-graphics-tmux-video.patch
      ./patches/kitty-graphics-align-rows.patch
      ./patches/kitty-graphics-loop-animations.patch
      ./patches/kitty-graphics-visit-video.patch
      ./patches/kitty-graphics-tmux-focus-keep-images.patch
    ];
  })
  (fromSource {
    pname = "koka-mode";
    src = "koka";
    files = ''("support/emacs/*.el")'';
  })
  (fromSource {
    pname = "tla-ts-mode";
    src = "tla-ts-mode";
  })
  (fromSource {
    pname = "quint-mode";
    src = "quint";
    files = ''("editor-plugins/emacs/*.el")'';
    packageRequires = [ epkgs.lsp-mode ];
  })
  (fromSource {
    pname = "org-include-inline";
    src = "org-include-inline";
  })
  # Ours: init.org loads their clones under editor/emacs-leaf/packages/ ahead of these builds
  (fromSource {
    pname = "markdown-appear";
    src = "markdown-appear";
    packageRequires = [ epkgs.markdown-mode ];
  })
  (fromSource {
    pname = "mermaid-inline";
    src = "mermaid-inline";
  })
  (fromSource {
    pname = "magit-hook-output";
    src = "magit-hook-output";
  })
  (fromSource {
    pname = "magit-log-lanes";
    src = "magit-log-lanes";
    packageRequires = [ epkgs.magit ];
  })
  (fromSource {
    pname = "magit-log-ci";
    src = "magit-log-ci";
    packageRequires = [ epkgs.magit ];
  })
  (fromSource {
    pname = "evil-block-ghost";
    src = "evil-block-ghost";
    packageRequires = [ epkgs.evil ];
  })
  (fromSource {
    pname = "forge-guard";
    src = "forge-guard";
    packageRequires = [ epkgs.forge ];
  })
]
