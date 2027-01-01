{
  config,
  pkgs,
  useX,
  ...
}:
{
  imports = [
    ./hardware-configuration.nix
    ./boot.nix
    ./de/x.nix
    ./de/wayland.nix
    ./env.nix
    ./modules.nix
    ./theme.nix
  ];

  # For `nixos-rebuild`:
  # virtualisation.vmVariant.virtualisation = {
  #   # diskSize = 4096; # 4 GiB
  #   # memorySize = 4096; # 4 GiB RAM
  #   # writableStoreUseTmpfs = false;
  # };

  networking.hostName = "tbm";
  # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.
  networking.networkmanager.enable = true; # Easiest to use and most distros use this by default.

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # List packages installed in system profile. To search, run:
  # $ nix search wget
  environment.systemPackages = with pkgs; [
    vim-full
    xclip
    wget
    curl
    unzip
    p7zip
    killall
    mlocate
    vulkan-tools

    xdpyinfo
    xev
    pavucontrol
    sysstat
    yad
    xdotool

    bash
    fish
    # zsh
    tmux
    # zellij
    w3m
    # wezterm
    feh
    tree
    difftastic
    # broken in nixos-unstable: pykeepass's OTP tests use secrets shorter than pyotp 2.12.5 accepts
    # qutebrowser
    firefox
    chromium
    zenity # Chromium/Electron pre-init error dialogs (e.g. "profile in use")
    ffmpeg
    dmenu
    rofi
    flameshot
    dragon-drop
    # (imagemagick.override { libwebpSupport = true ; })
    imagemagick

    # semi-DE
    # broken in nixos-unstable: https://github.com/NixOS/nixpkgs/pull/607165
    # ranger
    cmus

    # Dock
    # plank

    # wine: <https://nixos.wiki/wiki/Wine>
    # wineWowPackages.staging winetricks

    # virt manager: <https://discourse.nixos.org/t/virt-manager-cannot-find-virtiofsd/26752>
    virtiofsd

    # On creating a shared directory, add the following inside the `<filesystem>` tag:
    # <binary path="/run/current-system/sw/bin/virtiofsd"/>

    # iOS: <https://nixos.wiki/wiki/IOS>
    libimobiledevice
    ifuse
  ];

  programs.fish.enable = true;

  # Plover's HID machine reads the keyboards from /dev/hidraw*, which is root-only by default
  services.udev.packages = [
    (pkgs.writeTextDir "lib/udev/rules.d/70-plover-hid.rules" ''
      # Uni v4
      KERNEL=="hidraw*", ATTRS{idVendor}=="9000", ATTRS{idProduct}=="400d", TAG+="uaccess"
      # Mejiro31
      KERNEL=="hidraw*", ATTRS{idVendor}=="2784", ATTRS{idProduct}=="0001", TAG+="uaccess"
    '')
  ];
  # Permissive alternative from plover-flake's readme: every HID device, for the whole `dialout` group
  # services.udev.extraRules = ''
  #   KERNEL=="hidraw*", SUBSYSTEM=="hidraw", MODE="0660", GROUP="dialout"
  # '';

  users.users.tbm = {
    shell = pkgs.fish;
    isNormalUser = true;
    extraGroups = [
      "audio"
      "dialout"
      "docker"
      "input"
      "libvirtd"
      "networkManager"
      "wheel"
      "storage"
      "disk"
    ];
  };

  # Copy the NixOS configuration file and link it from the resulting system
  # (/run/current-system/configuration.nix). This is useful in case you
  # accidentally delete configuration.nix.
  # system.copySystemConfiguration = true;

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "22.11"; # Did you read the comment?
}
