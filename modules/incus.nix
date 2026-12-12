{
  conUsername,
  lib,
  ...
}: {
  # lxcfs is only for containers. incus.service already requires it, so let the
  # socket-activated daemon pull it in instead of starting it at every boot.
  systemd.services.lxcfs.wantedBy = lib.mkForce [];

  virtualisation.incus = {
    enable = true;
    socketActivation = true;
    preseed = {
      networks = [
        {
          config = {
            "ipv4.address" = "auto";
            "ipv6.address" = "none";
          };
          name = "incusbr0";
          type = "bridge";
        }
      ];

      profiles = [
        {
          devices = {
            eth0 = {
              name = "eth0";
              network = "incusbr0";
              type = "nic";
            };
            root = {
              path = "/";
              pool = "default";
              type = "disk";
            };
          };
          name = "default";
          project = "default";
        }
      ];

      storage_pools = [
        {
          config.size = "50GiB";
          driver = "zfs";
          name = "default";
        }
      ];
    };
  };

  users.users.${conUsername}.extraGroups = ["incus"];

  networking.nftables.enable = true;
  networking.firewall.interfaces.incusbr0 = {
    allowedTCPPorts = [53 67];
    allowedUDPPorts = [53 67];
  };

  custom.persist.root.cache.directories = ["/var/lib/incus"];
}
