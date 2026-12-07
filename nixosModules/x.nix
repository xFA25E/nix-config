{username, ...}: {
  programs.dconf.enable = true;

  qt = {
    enable = true;
    platformTheme = "gnome";
    style = "adwaita";
  };

  services = {
    displayManager.defaultSession = null;
    libinput.enable = true;

    xserver = {
      enable = true;
      xkb = {
        layout = "us,ru";
        options = "ctrl:swapcaps,grp:shifts_toggle";
        variant = "dvorak,ruu";
      };
      displayManager.startx.enable = true;
    };
  };

  users.users.${username}.extraGroups = ["video" "audio"];
}
