{
  config,
  pkgs,
  ...
}:
let
  sshKeys = import ../../ssh-keys.nix;
in
{
  # Enable the OpenSSH daemon.
  programs.ssh.startAgent = true;
  services.openssh = {
    enable = true;
    openFirewall = false; # we restrict to LAN below
  };

  # Only allow SSH from local network
  networking.firewall.extraCommands = ''
    iptables -A nixos-fw -p tcp --dport 22 -s 192.168.0.0/16 -j nixos-fw-accept
    iptables -A nixos-fw -p tcp --dport 22 -s 10.0.0.0/8 -j nixos-fw-accept
    iptables -A nixos-fw -p tcp --dport 22 -j nixos-fw-drop
  '';

  users.users.tbm.openssh.authorizedKeys.keys = builtins.filter (k: k != sshKeys.tbm) (
    builtins.attrValues sshKeys
  );

  # mDNS: discover and be discovered as `tbm.local` on the LAN
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    publish = {
      enable = true;
      addresses = true;
    };
  };

  # # https://nixos.org/manual/nixos/stable/index.html#module-services-flatpak
  # xdg.portal = {
  #   enable = true;
  #   # config.common.default = "gtk";
  #   # FIXME: I used to use this:
  #   extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
  # };

  # Enable `nix-ld`:
  programs.nix-ld.enable = true;

  # Audio
  # nixpkgs.config.pulseaudio = true;
  # hardware.pulseaudio = {
  #   enable = true;
  #   support32Bit = true;
  #   extraConfig = "load-module module-combine-sink";
  #   package = pkgs.pulseaudioFull;
  # };

  # https://opentabletdriver.net/Wiki/Install/Linux#nixos
  hardware.opentabletdriver.enable = true;

  # QMK
  hardware.keyboard.qmk.enable = true;

  # lower moise for microphones
  programs.noisetorch.enable = true;

  # `bitwig` is distributed with `flatpak` for example:
  # <https://flathub.org/apps/details/com.bitwig.BitwigStudio>
  # services.flatpak.enable = true;

  # iOS: <https://nixos.wiki/wiki/IOS>
  services.usbmuxd.enable = true;

  # mount command
  services.udisks2.enable = true;

  # automount
  services.gvfs.enable = true;

  # Bluetooth
  services.blueman.enable = true;

  # ollama takes a while to build
  # ollama: https://wiki.nixos.org/wiki/Ollama
  # services.ollama = {
  #   enable = true;
  #   acceleration = "cuda";
  # };

  hardware.bluetooth = {
    enable = true;
    # hsphfpd.enable = true; # HSP & HFP daemon
    settings = {
      General = {
        Enable = "Source,Sink,Media,Socket";
      };
    };
  };

  # # Bluetooth fix
  # # <https://github.com/NixOS/nixpkgs/issues/170573>
  # fileSystems."/var/lib/bluetooth" = {
  #   devic = "/persist/var/lib/bluetooth";
  #   options = [ "bind" "noauto" "x-systemd.automount" ];
  #   noCheck = true;
  # };

  # TODO: nedded?
  hardware.graphics.enable = true;
  hardware.graphics.enable32Bit = true;

  # FIXME: enable Nvidia only when the device is found
  # # https://nixos.wiki/wiki/Nvidia#Fix_graphical_corruption_on_suspend.2Fresume
  # hardware.nvidia.open = true;
  # # hardware.nvidia.powerManagement.enable = true;
  # hardware.nvidia-container-toolkit.enable = true;

  # Virtualization (virt-manager): <https://nixos.wiki/wiki/Virt-manager>
  virtualisation.libvirtd = {
    enable = true;
    qemu = {
      package = pkgs.qemu_kvm;
      runAsRoot = true;
    };
    # https://www.reddit.com/r/NixOS/comments/190qrpt/is_there_a_declarative_way_to_run_sudo_virsh/
    # $ sudo dirsh net-start default
    onBoot = "start";
  };

  # start default network for virt manager:
  # $ sudo virsh net-start default
  programs.virt-manager.enable = true;
  virtualisation.spiceUSBRedirection.enable = true;

  # Docker: <https://nixos.wiki/wiki/Docker>
  virtualisation.docker = {
    enable = true;
    rootless = {
      enable = true;
      # $DOCKER_HOST
      setSocketVariable = true;
    };
  };

  # i18n.inputMethod = {
  #   enabled = "fcitx5";
  #   fcitx5.addons = with pkgs; [ fcitx5-mozc fcitx5-gtk ];
  # };
  #
  # $ # To enable Mozc input, run:
  # $ fcitx5-configtool
  # $ # Find `mozc_tool`:
  # $ nix eval nixpkgs#fcitx5-mozc.outPath
  # $ # Old way:
  # $ # Input mode: romaji
  # $ /run/current-system/sw/lib/mozc/mozc_tool --mode_config_dialog

  # Enable CUPS to print documents.
  # services.printing.enable = true;

  # for high resolution
  services.spice-vdagentd.enable = true;

  # Steam: https://nixos.wiki/wiki/Steam
  programs.steam = {
    enable = true;
    remotePlay.openFirewall = true; # Open ports in the firewall for Steam Remote Play
    dedicatedServer.openFirewall = true; # Open ports in the firewall for Source Dedicated Server
  };

  programs.fish.enable = true;
}
