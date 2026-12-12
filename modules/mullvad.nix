{
  lib,
  pkgs,
  config,
  conUsername,
  ...
}: let
  mullvadCli = lib.getExe' config.services.mullvad-vpn.package "mullvad";
in {
  systemd.services.mullvad-daemon = {
    # https://github.com/mullvad/mullvadvpn-app/issues/3651
    environment.TALPID_NET_CLS_MOUNT_DIR = "/run/net-cls-v1";
    # Started on demand by the `mullvad` wrapper below, not at boot.
    wantedBy = lib.mkForce [];
  };

  # Shadows the real CLI: starts the daemon first if it isn't running,
  # so `mullvad connect` works as before. Stop it with `mullvad-off`.
  environment.systemPackages = [
    (lib.hiPrio (pkgs.writeShellApplication {
      name = "mullvad";
      text = ''
        if ! systemctl is-active --quiet mullvad-daemon.service; then
          systemctl start mullvad-daemon.service
          # The daemon takes a moment to open its control socket.
          for _ in $(seq 50); do
            ${mullvadCli} status >/dev/null 2>&1 && break
            sleep 0.1
          done
        fi
        exec ${mullvadCli} "$@"
      '';
    }))
    (pkgs.writeShellApplication {
      name = "mullvad-off";
      text = "systemctl stop mullvad-daemon.service";
    })
  ];

  # Lets the wrapper start (and you stop) the daemon without a password.
  security.polkit.extraConfig =
    # js
    ''
      polkit.addRule(function(action, subject) {
        if (action.id == "org.freedesktop.systemd1.manage-units" &&
            action.lookup("unit") == "mullvad-daemon.service" &&
            ["start", "stop"].indexOf(action.lookup("verb")) >= 0 &&
            subject.user == "${conUsername}") {
          return polkit.Result.YES;
        }
      });
    '';

  services.mullvad-vpn = {
    enable = true;
    enableExcludeWrapper = false;
  };

  networking.firewall.checkReversePath = lib.mkForce "strict";

  custom.persist.home.cache.directories = [".config/Mullvad VPN"];
}
