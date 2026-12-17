{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.khors-tunnel;
  inherit (lib) mkEnableOption mkOption mkIf types;
in {
  options.services.khors-tunnel = {
    enable = mkEnableOption "reverse SSH tunnel to khors";

    remotePort = mkOption {
      type = types.port;
      example = 2222;
      description = "Port opened on khors (127.0.0.1) that forwards back to this machine.";
    };

    localPort = mkOption {
      type = types.port;
      default = 22;
      description = "Local port the tunnel points to.";
    };

    host = mkOption {
      type = types.str;
      default = "litkov.one";
      description = "Hostname or IP of khors.";
    };

    sshPort = mkOption {
      type = types.port;
      default = 22;
      description = "SSH port of khors.";
    };

    remoteUser = mkOption {
      type = types.str;
      default = "tunnel";
      description = "Account on khors that holds the tunnel key.";
    };

    hostKey = mkOption {
      type = types.str;
      default = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOtHgputLmtvS/aOpUnPeh92DaeA4/j5LyrGTttED8OA";
      description = "khors' public host key, pinned in /etc/ssh/ssh_known_hosts.";
    };

    keyFile = mkOption {
      type = types.str;
      default = "/var/lib/khors-tunnel/id_ed25519";
      description = "Private key used for the tunnel (must be readable by the khors-tunnel user).";
    };
  };

  config = mkIf cfg.enable {
    users.users.khors-tunnel = {
      isSystemUser = true;
      group = "khors-tunnel";
      home = "/var/lib/khors-tunnel";
      createHome = true;
    };
    users.groups.khors-tunnel = {};

    programs.ssh.knownHosts.khors = {
      hostNames = [cfg.host];
      publicKey = cfg.hostKey;
    };

    systemd.services.khors-tunnel = {
      description = "Reverse SSH tunnel: ${cfg.host}:127.0.0.1:${toString cfg.remotePort} -> localhost:${toString cfg.localPort}";
      wants = ["network-online.target"];
      after = ["network-online.target"];
      wantedBy = ["multi-user.target"];
      startLimitIntervalSec = 0;

      serviceConfig = {
        User = "khors-tunnel";
        Group = "khors-tunnel";
        ExecStart = lib.concatStringsSep " " [
          "${pkgs.openssh}/bin/ssh"
          "-F none"
          "-N"
          "-i ${cfg.keyFile}"
          "-o IdentitiesOnly=yes"
          "-o BatchMode=yes"
          "-o ExitOnForwardFailure=yes"
          "-o ForkAfterAuthentication=no"
          "-o ServerAliveInterval=30"
          "-o ServerAliveCountMax=3"
          "-o ControlMaster=no"
          "-o ControlPath=none"
          "-o LogLevel=INFO"
          "-o StrictHostKeyChecking=yes"
          "-R 127.0.0.1:${toString cfg.remotePort}:localhost:${toString cfg.localPort}"
          "-p ${toString cfg.sshPort}"
          "${cfg.remoteUser}@${cfg.host}"
        ];
        Restart = "always";
        RestartSec = 10;

        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectSystem = "strict";
        ProtectHome = true;
      };
    };
  };
}
