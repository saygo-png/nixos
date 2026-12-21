{
  config,
  conUsername,
  ...
}: let
  homeConfig = config.home-manager.users.${conUsername};
in {
  nix.settings.use-xdg-base-directories = true;

  environment.sessionVariables = {
    GOPATH = "${homeConfig.xdg.dataHome}/go";
    GNUPGHOME = "${homeConfig.xdg.dataHome}/gnupg";
    WINEPREFIX = "${homeConfig.xdg.dataHome}/wine";
    CARGO_HOME = "${homeConfig.xdg.dataHome}/cargo";
    XAUTHORITY = ''''${XDG_RUNTIME_DIR}/Xauthority'';
    RUSTUP_HOME = "${homeConfig.xdg.dataHome}/rustup";
    ANDROID_HOME = "${homeConfig.xdg.dataHome}/android";
    ANDROID_USER_HOME = "${homeConfig.xdg.dataHome}/android";
    DOTNET_CLI_HOME = "${homeConfig.xdg.dataHome}/dotnet";
    HISTFILE = "${homeConfig.xdg.stateHome}/bash/history";
    GRADLE_USER_HOME = "${homeConfig.xdg.dataHome}/gradle";
    PARALLEL_HOME = "${homeConfig.xdg.configHome}/parallel";
    MYSQL_HISTFILE = "${homeConfig.xdg.stateHome}/mysql/history";
    NUGET_PACKAGES = "${homeConfig.xdg.cacheHome}/NuGetPackages";
    PYTHON_HISTORY = "${homeConfig.xdg.cacheHome}/python_history"; # Python 3.13+
    ZDOTDIR = "${homeConfig.xdg.configHome}/zsh";
    COOKIECUTTER_CONFIG = "${homeConfig.xdg.configHome}/cookiecutter/config.yaml";
    NPM_CONFIG_USERCONFIG = "${homeConfig.xdg.configHome}/npm/npmrc";
    _JAVA_OPTIONS = "-Djava.util.prefs.userRoot=${homeConfig.xdg.configHome}/java";
  };

  nixpkgs.overlays = [
    (_final: prev: {
      steam = prev.steam.override {
        extraEnv = config.const.gamingVars;
        extraBwrapArgs =
          ["--bind $XDG_DATA_HOME/steam-home $HOME"]
          ++ map (dir: "--ro-bind $HOME/${dir} $HOME/${dir}") [
            ".config/dconf"
            ".config/fontconfig"
            ".config/gtk-2.0"
            ".config/gtk-3.0"
            ".config/gtk-4.0"
            ".icons"
            ".local/share/icons"
            ".themes"
            "builds/phasmoread"
          ]
          ++ map (dir: "--bind $HOME/${dir} $HOME/${dir}") [
            ".cache/mesa_shader_cache"
            ".cache/mesa_shader_cache_db"
            ".cache/radv_builtin_shaders"
            ".local/share/mangohud" # benchmark logs (output_folder in gaming.nix)
          ]
          ++ [
            "--unsetenv XDG_CACHE_HOME"
            "--unsetenv XDG_CONFIG_HOME"
            "--unsetenv XDG_DATA_HOME"
            "--unsetenv XDG_STATE_HOME"
          ];
      };
    })
  ];

  custom.persist = {
    home = {
      directories = [
        ".local/share/PrismLauncher"
        ".local/share/drug2"
        ".local/share/gnupg"
        ".local/bin"

        ".ssh"
        "Misc"
        "builds"
        "Documents"
        "Music"
        "nixos"
        "Pictures"
        "Sync"
        "Games/persisted"
        "Videos/backup"
      ];
      cache = {
        directories = [
          ".local/state/cabal"
          ".local/state/lazygit"
          ".local/state/wireplumber"
          ".local/state/mpv"

          "Games/cache"
          "Videos/no-backup"
          "Downloads"

          ".local/share/direnv"
          ".local/share/nix"
          ".local/share/org.localsend.localsend_app"
          ".local/share/steam-home"
          ".local/share/nvim"
          ".local/share/zoxide"

          ".cache/Borg"
          ".cache/keepassxc"

          ".cache/Dconf"

          ".cache/cabal"
          ".cache/hie-bios"

          ".cache/nix"
          ".cache/Direnv"
          ".cache/nix-index"
          ".cache/npm"
          ".cache/tealdeer"

          ".config/nix"
          ".config/cabal" # For some reason cabal seems to put artifacts here?
          ".config/librewolf-${conUsername}"
        ];
      };
    };
  };

  home-manager.users.${conUsername} = {
    xdg.enable = true;

    xresources.path = "${homeConfig.xdg.configHome}/.xresources";

    home.preferXdgDirectories = true;

    home.shellAliases = {
      # feh = "feh --no-fehbg";
      # pidgin = "pidgin --config=${homeConfig.xdg.dataHome}/purple";
      # svn = "svn --config-dir ${homeConfig.xdg.configHome}/subversion";
      gdb = "gdb -n -x ${homeConfig.xdg.configHome}/gdb/init";
      wget = "wget --hsts-file=\"${homeConfig.xdg.dataHome}/wget-hsts\"";
    };
    xdg = {
      configFile = {
        "cookiecutter/config.yaml".text = ''
          cookiecutters_dir: ${homeConfig.xdg.configHome}/cookiecutters/
          replay_dir: ${homeConfig.xdg.cacheHome}/cookiecutter/
        '';

        "npm/npmrc".text = ''
          prefix=${homeConfig.xdg.dataHome}/npm
          cache=${homeConfig.xdg.cacheHome}/npm
          init-module=${homeConfig.xdg.configHome}/npm/config/npm-init.js
        '';
      };
    };
  };
}
