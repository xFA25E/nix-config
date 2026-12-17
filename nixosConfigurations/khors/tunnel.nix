_: {
  users.groups.tunnel = {};
  users.users.tunnel = {
    isSystemUser = true;
    group = "tunnel";
    useDefaultShell = true;
    openssh.authorizedKeys.keys = [
      ''restrict,port-forwarding,permitlisten="127.0.0.1:2222",command="false" ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAII/70BPrXaZhCEp4kyDOWCRWbzSuw4EtZfLiOi5lm5GC svarog-tunnel''
    ];
  };
}
