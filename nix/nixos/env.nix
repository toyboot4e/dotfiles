{
  config,
  pkgs,
  ...
}:
{
  nix = {
    settings.auto-optimise-store = true;

    gc.dates = "weekly";
  };

  # <https://nixos.wiki/wiki/Environment_variables>
  environment.sessionVariables = import ../xdg-variables.nix // {
    EDITOR = "nvim -u NONE";
    BROWSER = "firefox";
    DEFAULT_BROWSER = "firefox";
    TERMINAL = "alacritty";

    GTK_IM_MODULE = "fcitx";
    QT_IM_MODULE = "fcitx";
    XMODIFIERS = "@im=fcitx";
    GLFW_IM_MODULE = "ibus";

    PATH = [
      "\${XDG_BIN_HOME}"
    ];

    # QT_QPA_PLATFORM = "wayland;xcb";
  };
}
