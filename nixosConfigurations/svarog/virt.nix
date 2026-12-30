{
  config,
  pkgs,
  username,
  ...
}: {
  hardware.graphics.enable32Bit = true;
  networking.firewall.interfaces.wg0.allowedTCPPorts = [3389];
  programs.virt-manager.enable = true;

  systemd = {
    services.win-rdp = {
      requires = ["win-rdp.socket"];
      after = ["win-rdp.socket"];
      serviceConfig = {
        ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd 192.168.122.192:3389";
        DynamicUser = true;
      };
    };

    sockets.win-rdp = {
      wantedBy = ["sockets.target"];
      socketConfig = {
        ListenStream = "10.77.0.2:3389";
        FreeBind = true;
      };
    };
  };

  users.users.${username}.extraGroups = ["libvirtd"];

  virtualisation.libvirtd = {
    enable = true;
    qemu = {
      swtpm.enable = true;
      vhostUserPackages = [pkgs.virtiofsd];
    };
  };
}
