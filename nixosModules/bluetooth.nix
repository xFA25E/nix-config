_: {
  boot.kernelModules = ["uhid"];
  hardware.bluetooth = {
    enable = true;
    settings = {
      General = {
        ControllerMode = "dual";
        JustWorksRepairing = "always";
        FastConnectable = true;
      };
      Policy.AutoEnable = true;
    };
    input.General = {
      ClassicBondedOnly = false;
      UserspaceHID = true;
    };
  };
  services.blueman.enable = true;
}
