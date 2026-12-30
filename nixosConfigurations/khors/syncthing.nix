_: {
  services = {
    syncthing.enable = true;
    syncthing.guiAddress = "10.77.0.1:8384";
  };

  systemd.services.syncthing = {
    after = ["wireguard-wg0.service"];
    wants = ["wireguard-wg0.service"];
  };

  networking.firewall.interfaces.wg0.allowedTCPPorts = [8384];
}
