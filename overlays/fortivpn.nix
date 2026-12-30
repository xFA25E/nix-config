{
  writeShellApplication,
  openfortivpn,
  gnugrep,
  pass,
  gnupg,
  symlinkJoin,
}: let
  fortivpn-pass = writeShellApplication {
    name = "fortivpn-pass";
    runtimeInputs = [openfortivpn gnugrep pass gnupg];
    text = ''
      entry="''${1:-''${VPN_PASS_ENTRY:?pass an entry or set VPN_PASS_ENTRY}}"
      secret="$(pass show "$entry")"
      get() { grep -oP "^$1:\s*\K.*" <<< "$secret" || true; }

      {
        echo "password = $(head -n1 <<< "$secret")"
        echo "username = $(get login)"
        echo "host = $(get host)"
        echo "port = $(get port)"
        cert="$(get trusted_cert)"
        if [[ -n $cert ]]; then echo "trusted-cert = $cert"; fi
      } | sudo -A openfortivpn -c /dev/stdin
    '';
  };

  fortivpn = writeShellApplication {
    name = "fortivpn";
    text = ''
      entry="''${VPN_PASS_ENTRY:?not set, is direnv loaded?}"
      unit="fortivpn@$(systemd-escape "$entry").service"
      case "''${1:-}" in
        up)     systemctl --user start "$unit" ;;
        down)   systemctl --user stop  "$unit" ;;
        log)    journalctl --user -fu  "$unit" ;;
        status) systemctl --user status "$unit" ;;
        list)   systemctl --user list-units 'fortivpn@*' ;;
        *)      echo "usage: fortivpn up|down|log|status" >&2; exit 1 ;;
      esac
    '';
  };
in
  symlinkJoin {
    name = "fortivpn";
    paths = [fortivpn-pass fortivpn];
  }
