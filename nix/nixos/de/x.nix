{
  useX,
  lib,
  config,
  pkgs,
  ...
}:
let
  # On X11 a single resource, `Xft.dpi`, drives everything: GTK (so Firefox) and
  # i3/i3bar scale by `Xft.dpi / 96`. It is one value for the whole display -- X11
  # has no per-output equivalent -- so `set-dpi` publishes the primary output's.
  #
  # Per-monitor values are declared here rather than in a stray dotfile, mirroring
  # the way-displays `SCALE`/`NAME_DESC` list on the sway side (de/wayland.nix).
  # Keys are the EDID display-name descriptor (tag 0xFC); `set-dpi` prints the
  # detected name alongside the DPI it applied, so attach a monitor and run it to
  # learn the key. Alacritty is exempt: `WINIT_X11_SCALE_FACTOR = "randr"` below
  # makes winit derive its own per-output scale straight from EDID.
  dpiByMonitor = {
    # 15.6" 1920x1080 portable panel. Measures ~140 dpi, but it sits closer than a
    # desktop monitor, so 1.25x -- the vendor scale for 15.6" FHD -- not 1.5x.
    "InnoView" = 120;
    # 27" 5120x2880. 1.5x, matching `output ... scale 1.5` in linux/sway/config.
    "BenQ PD2730S" = 144;
  };

  # A monitor that is not listed above falls back to its measured EDID DPI, but is
  # left at 96 below this threshold: panels in the 120-150 range are borderline, so
  # list them above rather than letting the fallback guess.
  hidpiThreshold = 150;

  dpiCases = lib.concatStringsSep "\n" (
    lib.mapAttrsToList (
      monitor: dpi: "      ${lib.escapeShellArg monitor}) dpi=${toString dpi} ;;"
    ) dpiByMonitor
  );

  set-dpi = pkgs.writeShellApplication {
    name = "set-dpi";
    runtimeInputs = with pkgs; [
      xrandr
      xrdb
      gawk
    ];
    text = ''
      # set-dpi [DPI] -- with an explicit DPI, publish it as-is. Otherwise identify
      # the primary output, look its EDID display name up in the table baked in from
      # `dpiByMonitor`, and fall back to the measured DPI when it is not listed.
      dpi="''${1:-}"

      if [ -z "$dpi" ]; then
        # Primary output (or the first connected one): name, horizontal px, horizontal mm.
        output=""; px=0; mm=0
        read -r output px mm < <(xrandr --query | awk '
        / connected/ {
          n = $1; px = 0; mm = 0
          for (i = 1; i <= NF; i++) {
            if ($i ~ /^[0-9]+x[0-9]+\+-?[0-9]+\+-?[0-9]+$/) { split($i, a, "x"); px = a[1] }
            if ($i ~ /^[0-9]+mm$/ && $(i + 1) == "x")         { mm = $i + 0 }
          }
          if (px > 0 && mm > 0) {
            if ($0 ~ / primary /) { pn = n; ppx = px; pmm = mm }
            else if (!fn)         { fn = n; fpx = px; fmm = mm }
          }
        }
        END {
          if (pn)      print pn, ppx, pmm
          else if (fn) print fn, fpx, fmm
        }
      ') || true

        monitor=""
        if [ -n "''${output:-}" ]; then
          # EDID is only exposed by `xrandr --verbose` here: /sys/class/drm/*/edid
          # reads back empty on this machine. Descriptor blocks start at byte 54,
          # four of 18 bytes each; tag 0xFC holds the display name.
          monitor=$(xrandr --verbose | awk -v want="$output" '
            $1 == want && $2 == "connected"  { inout = 1; next }
            inout && $1 == "EDID:"           { ined = 1; next }
            ined && $1 ~ /^[0-9a-f]{32}$/    { hex = hex $1; next }
            ined                             { ined = 0; inout = 0 }
            END {
              for (b = 0; b < 4; b++) {
                d = substr(hex, 109 + b * 36, 36)
                if (substr(d, 1, 10) != "000000fc00") continue
                t = substr(d, 11); name = ""
                for (i = 1; i <= length(t); i += 2) {
                  c = strtonum("0x" substr(t, i, 2))
                  if (c == 10 || c == 0) break
                  name = name sprintf("%c", c)
                }
                sub(/ +$/, "", name); print name; exit
              }
            }
          ') || monitor=""
        fi

        case "$monitor" in
      ${dpiCases}
        esac

        if [ -z "$dpi" ] && [ -n "''${mm:-}" ] && [ "$mm" -gt 0 ]; then
          dpi=$(awk -v px="$px" -v mm="$mm" -v t=${toString hidpiThreshold} 'BEGIN {
            d = px * 25.4 / mm
            if (d < t) { print 96; exit }
            # Snap to 24 dpi steps so the scale factor is a clean 1.25, 1.5, 1.75, ...
            printf "%d\n", int(d / 24 + 0.5) * 24
          }')
        fi
      fi

      # No monitor attached, or an EDID with no usable physical size.
      dpi="''${dpi:-96}"

      echo "Xft.dpi: $dpi" | xrdb -merge
      if [ -n "''${monitor:-}" ]; then
        echo "Xft.dpi = $dpi ($monitor)"
      else
        echo "Xft.dpi = $dpi"
      fi
    '';
  };
in
lib.mkIf useX {
  # X11 + i3
  # https://nixos.wiki/wiki/I3
  # links /libexec from derivations to /run/current-system/sw
  # TODO: needed?
  environment.pathsToLink = [ "/libexec" ];

  # For transparent windows:
  services.picom = {
    enable = true;
    backend = "glx";
    vSync = true;
  };

  services.displayManager.defaultSession = "none+i3";

  # `set-dpi` is also on PATH so it can be re-run by hand (or from i3) after a
  # monitor swap; re-run it, then restart Alacritty/Firefox to pick up the change.
  environment.systemPackages = [ set-dpi ];

  services.autorandr = {
    enable = true;
    matchEdid = true;
    defaultTarget = "horizontal";
    hooks.postswitch.set-dpi = "${lib.getExe set-dpi}";
  };

  services.xserver = {
    enable = true;
    # No `dpi = ...` here: let the X server take the physical size from EDID and let
    # `set-dpi` publish the matching `Xft.dpi`, which is what applications actually read.

    displayManager.sessionCommands = ''
      ${lib.getExe set-dpi}
    '';

    # output the configuration file to `/etc/X11/xorg.conf` so that I can see it easily:
    exportConfiguration = true;

    # reduce teardown/flash
    deviceSection = ''
      Option "TearFree" "true"
    '';

    desktopManager = { };

    # FIXME: enable Nvidia only when the device is found
    # # https://nixos.wiki/wiki/Nvidia
    # videoDrivers = ["nvidia"];
    # # less screen tearing
    # screenSection = ''
    #   Option         "metamodes" "nvidia-auto-select +0+0 {ForceFullCompositionPipeline=On}"
    #   Option         "AllowIndirectGLXProtocol" "off"
    #   Option         "TripleBuffer" "on"
    # '';

    # WM
    windowManager.i3 = {
      enable = true;

      extraPackages = with pkgs; [
        dmenu
        # TODO: Rofi here?
        # rofi
        i3status
        i3lock
        i3blocks # if you are planning on using i3blocks over i3status
      ];
    };

    # Keyboard
    # https://nixos.wiki/wiki/Keyboard_Layout_Customization
    # xkb.layout = "jp";
    # xkbModel = "ja106";
    xkb.layout = "us";
    xkb.options = "ctrl:nocaps";
  };

  # Thanks to Xft.dpi, 1 is good:
  environment.sessionVariables.QT_AUTO_SCREEN_SCALE_FACTOR = "1";

  # X11 has a single global `Xft.dpi`, which winit uses by default. `randr` makes
  # it derive each window's scale from the EDID of the output the window is on,
  # and rescale when the window moves, so Alacritty is correct on mixed-DPI
  # monitors. Sizes in `alacritty.toml` are therefore points at 96 dpi.
  environment.sessionVariables.WINIT_X11_SCALE_FACTOR = "randr";

  console.keyMap = "us";
}
