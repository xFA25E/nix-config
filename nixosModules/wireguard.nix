{
  config,
  lib,
  ...
}: let
  me = config.networking.hostName;
  isHub = me == "khors";
  hosts = {
    khors = {
      ip = "10.77.0.1";
      publicKey = "neElVaYNuTdvj4JNlnHDX2kdCGXgoqUfUmxBexEsWic=";
    };
    svarog = {
      ip = "10.77.0.2";
      publicKey = "i0FYd+d014CmOGrOuvN6Aguy/yCBWEfmvjbwFp+eLm4=";
    };
    veles = {
      ip = "10.77.0.3";
      publicKey = "JKwfnB33RMSxIx5I3vxY3wR7Xa4kZDu9KutWeooKMkg=";
    };
  };
in {
  networking.wireguard.interfaces.wg0 = {
    ips = ["${hosts.${me}.ip}/24"];
    privateKeyFile = "/var/lib/wireguard/wg0.key";
    listenPort = lib.mkIf isHub 51820;
    peers =
      if isHub
      then
        lib.mapAttrsToList (_: h: {
          inherit (h) publicKey;
          allowedIPs = ["${h.ip}/32"];
        }) (removeAttrs hosts [me])
      else [
        {
          publicKey = hosts.khors.publicKey;
          endpoint = "litkov.one:51820"; # real IP, not "khors"
          allowedIPs = ["10.77.0.0/24"];
          persistentKeepalive = 25;
        }
      ];
  };

  networking.firewall.allowedUDPPorts = lib.mkIf isHub [51820];
  boot.kernel.sysctl."net.ipv4.ip_forward" = lib.mkIf isHub 1;

  networking.hosts =
    lib.mapAttrs'
    (name: h: lib.nameValuePair h.ip [name])
    (removeAttrs hosts [me]);
}
