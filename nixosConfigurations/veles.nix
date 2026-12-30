{
  config,
  inputs,
  lib,
  modulesPath,
  pkgs,
  ...
}: {
  imports = [
    inputs.nixos-hardware.nixosModules.lenovo-thinkpad-t480
    inputs.self.nixosModules.base
    inputs.self.nixosModules.bluetooth
    inputs.self.nixosModules.desktop
    inputs.self.nixosModules.home
    inputs.self.nixosModules.pipewire
    inputs.self.nixosModules.x
    inputs.self.nixosModules.sshd
    inputs.self.nixosModules.podman
    inputs.self.nixosModules.wireguard
    inputs.self.nixosModules.avahi

    {
      hardware.graphics = {
        enable = true;
        extraPackages = [pkgs.intel-media-driver];
      };
      environment.systemPackages = [pkgs.moonlight-qt];
    }
  ];

  boot = {
    initrd = {
      availableKernelModules = ["xhci_pci" "nvme" "usb_storage" "usbhid" "sd_mod"];
      kernelModules = [];
      luks.devices."enc".device = "/dev/disk/by-label/luks";
    };
    kernelModules = [];
    extraModulePackages = [];
    loader = {
      systemd-boot.enable = true;
      efi.canTouchEfiVariables = true;
    };
  };

  fileSystems = {
    "/" = {
      label = "nixos";
      fsType = "btrfs";
      options = ["subvol=root" "compress=zstd"];
    };

    "/home" = {
      label = "nixos";
      fsType = "btrfs";
      options = ["subvol=home" "compress=zstd"];
    };

    "/nix" = {
      label = "nixos";
      fsType = "btrfs";
      options = ["subvol=nix" "compress=zstd" "noatime"];
    };

    "/boot" = {
      label = "ESP";
      fsType = "vfat";
      options = ["fmask=0022" "dmask=0022"];
    };
  };

  hardware.cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  networking = {
    hostName = "veles";
    networkmanager.enable = true;
    useDHCP = lib.mkDefault true;
  };

  networking.networkmanager.ensureProfiles.profiles = {
    "Wired Connection 1" = {
      connection.type = "ethernet";
      connection.id = "Wired Connection 1";
      connection.interface-name = "enp0s31f6"; # Make sure this matches your interface
      connection.autoconnect = true;

      ipv4.method = "manual";
      ipv4.addresses = "192.168.10.200/24";
      ipv4.gateway = "255.255.255.0";
      ipv4.dns = "8.8.8.8";
      ipv4.route-metric = 1000;
    };
  };

  services.btrfs.autoScrub = {
    enable = true;
    interval = "monthly";
    fileSystems = ["/"];
  };

  swapDevices = [{device = "/swap/swapfile";}];
  system.stateVersion = "24.11";

  programs.virt-manager.enable = true;
  environment.systemPackages = let
    vmIp = "192.168.122.192";
    rdpUser = "root";

    win11 = pkgs.writeShellApplication {
      name = "win11";
      runtimeInputs = with pkgs; [openssh freerdp];
      text = ''
        ssh svarog virsh -c qemu:///system start win11 2>/dev/null || true

        echo "waiting for Windows..."
        ssh svarog "until timeout 1 bash -c '</dev/tcp/${vmIp}/3389' 2>/dev/null; do sleep 2; done"

        xfreerdp /v:svarog /u:${rdpUser} /dynamic-resolution /network:auto "$@"
      '';
    };

    win11-off = pkgs.writeShellApplication {
      name = "win11-off";
      runtimeInputs = [pkgs.openssh];
      text = ''
        ssh svarog virsh -c qemu:///system shutdown win11
      '';
    };
  in [win11 win11-off];
}
