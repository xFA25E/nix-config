{
  config,
  inputs,
  lib,
  modulesPath,
  pkgs,
  username,
  ...
}: {
  imports = [
    inputs.nixos-hardware.nixosModules.common-cpu-intel-cpu-only
    inputs.nixos-hardware.nixosModules.common-gpu-nvidia-nonprime
    inputs.nixos-hardware.nixosModules.common-pc
    inputs.nixos-hardware.nixosModules.common-pc-ssd
    inputs.self.nixosModules.base
    inputs.self.nixosModules.bluetooth
    inputs.self.nixosModules.desktop
    inputs.self.nixosModules.podman
    inputs.self.nixosModules.home
    inputs.self.nixosModules.nvidia
    inputs.self.nixosModules.pipewire
    inputs.self.nixosModules.x
    inputs.self.nixosModules.zsa
    inputs.self.nixosModules.ollama
    inputs.self.nixosModules.sshd
    inputs.self.nixosModules.khors-tunnel
    inputs.self.nixosModules.wireguard
    inputs.self.nixosModules.avahi

    ./virt.nix

    {
      services.sunshine = {
        enable = true;
        autoStart = true;
        openFirewall = true;
        package = pkgs.sunshine.override {cudaSupport = true;};
        settings = {
          capture = "x11";
          encoder = "nvenc";
        };
      };
    }
  ];

  boot = {
    extraModulePackages = [];
    initrd = {
      availableKernelModules = ["ahci" "nvme" "sd_mod" "usb_storage" "xhci_pci"];
      kernelModules = [];
    };
    kernelModules = ["kvm-amd"];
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
      label = "EFI";
      fsType = "vfat";
      options = ["fmask=0022" "dmask=0022"];
    };

    "/mnt/backup-local" = {
      device = "/dev/disk/by-label/backup-local";
      fsType = "ext4";
      options = ["defaults" "noatime" "nofail" "user"];
    };
  };

  hardware.cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  networking = {
    hostName = "svarog";
    networkmanager.enable = true;
    useDHCP = lib.mkDefault true;
  };

  swapDevices = [{device = "/swap/swapfile";}];
  system.stateVersion = "24.11";

  services = {
    btrfs.autoScrub = {
      enable = true;
      interval = "monthly";
      fileSystems = ["/"];
    };

    teamviewer.enable = true;

    # xserver.deviceSection = ''
    #   Option "ConnectedMonitor" "HDMI-0, DP-0"
    # '';
  };

  services.khors-tunnel = {
    enable = true;
    remotePort = 2222;
  };
}
