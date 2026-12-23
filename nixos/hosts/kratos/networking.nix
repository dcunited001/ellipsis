{
  config,
  lib,
  pkgs,
  ...
}:
{
  services.avahi = {
    nssmdns4 = true;
    nssmdns6 = false;
    publish.enable = true;
    settiings.publish = {
      workstation = false;
      addresses = false;
    };
    settings.server = {
      allow-point-to-point = false;
      use-ipv4 = true;
      use-ipv6 = false;
      allowInterfaces = [
        "enp4s0"
        "wlp4s0" # todo: remove
      ];
      denyInterfaces = [
        "enp5s0"
        "ztugatqaer"
      ];
    };
    wideArea = false;
    allowPointToPoint = false;
  };

  # for split-brane dns ... idk that this is sufficient
  services.resolved.enable = true;
  services.resolved = {
    settings.Resolve.DNS = config.networking.nameservers;
  };

  networking.useDHCP = false;
  networking.hostName = "kratos";
  networking.networkmanager.enable = true;
  networking.networkmanager = {
    dns = "systemd-resolved";
    plugins = [ pkgs.networkmanager-openvpn ];
  };
}
