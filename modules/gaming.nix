{
  lib,
  pins,
  pkgs,
  config,
  conUsername,
  ...
}: {
  const.gamingVars = {
    PROTON_LOCAL_SHADER_CACHE = "1";
    MESA_SHADER_CACHE_MAX_SIZE = "100G";
    AMD_VULKAN_ICD = "RADV";
  };

  hardware.graphics = {
    # Pinned, see nix-meta/pins.nix.
    package = pins.mesa;
    package32 = pins.mesa32;
  };

  services.ananicy = {
    enable = true;
    package = pkgs.ananicy-cpp;
    rulesProvider = pkgs.ananicy-rules-cachyos;
  };

  custom.persist.home = {
    directories = [
      ".local/share/lutris"
      ".local/share/applications" # For lutris menu entries
    ];
    cache.directories = [
      ".cache/lutris"

      ".cache/radv_builtin_shaders"
      ".cache/mesa_shader_cache_db"
      ".cache/mesa_shader_cache"

      ".local/share/mangohud" # benchmark logs
    ];
  };

  custom.allowedUnfreePkgs = [
    pkgs.steam
    pkgs.steam-run
    pkgs.steam-unwrapped
  ];

  # This fixes lag in Saints Row: The Third
  # game tries to connect to a dead server which freezes the game for a bit
  networking.extraHosts = ''
    127.0.0.1 sr3.hydra.agoragames.com
  '';

  # I only use this to play Diablo 3 sometimes, so make it lazy.
  custom.lazyPackages = let
    proton = pins.proton-ge;
  in [
    (pkgs.writeShellApplication {
      name = "lutris";
      text = ''
        runners="''${XDG_DATA_HOME:-$HOME/.local/share}/lutris/runners/wine"
        mkdir -p "$runners"
        ln -sfn ${proton} "$runners/${lib.toLower proton.name}"
        exec ${lib.getExe (pkgs.lutris.override {steamSupport = false;})} "$@"
      '';
    })
  ];

  programs = {
    steam = {
      enable = true;
      # Steam runs with its own $HOME (steam-home, see xdgDirsEnforcement.nix),
      # so it never sees ~/.config/MangoHud. Point MangoHud at the generated
      # file in the store, and mount just that file into Proton's runtime
      # container (pressure-vessel), which doesn't see /nix/store.
      package = let
        mangohudConf = config.home-manager.users.${conUsername}.xdg.configFile."MangoHud/MangoHud.conf".source;
      in
        # Merged into the overlay's extraEnv (xdgDirsEnforcement.nix), not replacing it.
        pkgs.steam.override (prev: {
          extraEnv =
            (prev.extraEnv or {})
            // {
              MANGOHUD_CONFIGFILE = mangohudConf;
              PRESSURE_VESSEL_FILESYSTEMS_RO = mangohudConf;
            };
        });
      gamescopeSession.enable = true;
      extraCompatPackages = [pins.proton-ge];
    };
  };

  # Shift_L+F2 logs 60s, Shift_R+F9 resets the averages, Shift_R+F12 hides it.
  home-manager.users.${conUsername} = {config, ...}: {
    programs.mangohud = {
      enable = true;
      package = pkgs.mangohud.override {
        lowerBitnessSupport = false;
        gamescopeSupport = false;
        nvidiaSupport = false;
      };
      settings = {
        fps = true;
        frametime = true;
        frame_timing = true; # frame-time graph, stutters show as spikes
        # avg, 1% low, 1% high (MangoHud labels them AVG, 1%, 99%)
        fps_metrics = ["avg" "0.01" "0.99"];
        cpu_stats = true;
        core_load = true; # per-thread load: one pegged thread = CPU-bound
        gpu_stats = true;
        vram = true;
        # Stylix sets font_size=12 with font_scale=1.33, and MangoHud renders
        # at 12 then stretches it, which blurs the text. Render at full size instead.
        font_size = lib.mkForce 20;
        font_size_text = lib.mkForce 20;
        font_scale = lib.mkForce 1.0;
        log_duration = 180;
        output_folder = "${config.xdg.dataHome}/mangohud";
      };
    };
  };

  # Windows-style thread synchronization in the kernel, for Proton with
  # PROTON_USE_NTSYNC=1. Cheaper than its fallbacks in CPU-bound games.
  boot.kernelModules = ["ntsync"];

  environment.variables = config.const.gamingVars;

  # Taken from https://github.com/fufexan/nix-gaming
  boot.kernel.sysctl = {
    # From CachyOS. The NMI watchdog takes a CPU performance counter and
    # interrupts every CPU periodically, to detect hard lockups.
    "kernel.nmi_watchdog" = 0;
    # 20-shed.conf
    "kernel.sched_cfs_bandwidth_slice_us" = 3000;
    # 20-net-timeout.conf
    # This is required due to some games being unable to reuse their TCP ports
    # if they're killed and restarted quickly - the default timeout is too large.
    "net.ipv4.tcp_fin_timeout" = 5;
    # 30-splitlock.conf
    # Prevents intentional slowdowns in case games experience split locks
    # This is valid for kernels v6.0+
    "kernel.split_lock_mitigate" = 0;
    # 30-vm.conf
    # USE MAX_INT - MAPCOUNT_ELF_CORE_MARGIN.
    # see comment in include/linux/mm.h in the kernel tree.
    "vm.max_map_count" = 2147483642;
  };
}
