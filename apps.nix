pkgs: {
  default = {
    type = "app";
    program = "${pkgs.preparehd}/bin/preparehd";
  };
  install_keys = {
    type = "app";
    program = "${pkgs.install_keys}/bin/install_keys";
  };
  switch = {
    type = "app";
    program = toString (pkgs.writeShellScript "switch" ''
      sudo -A nixos-rebuild switch --print-build-logs --flake ~/Documents/projects/nix-config
    '');
  };
  deployVeles = {
    type = "app";
    program = toString (pkgs.writeShellScript "deployVeles" ''
      nixos-rebuild -L switch --flake .#veles --target-host veles \
                              --ask-sudo-password --print-build-logs
    '');
  };
  deployKhors = {
    type = "app";
    program = toString (pkgs.writeShellScript "deployKhors" ''
      nixos-rebuild -L switch --flake .#khors --target-host khors \
                              --ask-sudo-password --print-build-logs
    '');
  };
}
