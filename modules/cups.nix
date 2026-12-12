{pkgs, ...}: {
  services.printing = {
    enable = true;
    startWhenNeeded = true;
    listenAddresses = ["localhost:631"];
    openFirewall = false;
    browsing = false; # don't advertise printers to the network
    defaultShared = false;
    browsed.enable = false; # no cups-browsed daemon
    webInterface = false; # printer is declared below, so the web UI isn't needed
    stateless = true;
    drivers = [pkgs.epson-escpr]; # includes the L3150 PPD
  };

  # Runs lpadmin in cups.service's postStart, so it only happens while cupsd is up.
  hardware.printers = {
    ensurePrinters = [
      {
        name = "Epson_L3150";
        description = "Epson L3150";
        deviceUri = "socket://192.168.0.4:9100";
        model = "epson-inkjet-printer-escpr/Epson-L3150_Series-epson-escpr-en.ppd";
        ppdOptions = {
          PageSize = "A4";
        };
      }
    ];
    ensureDefaultPrinter = "Epson_L3150";
  };
}
