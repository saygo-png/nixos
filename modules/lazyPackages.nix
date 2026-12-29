# Packages that comma-bg evaluates and builds only when launched.
{
  lib,
  pkgs,
  config,
  ...
}: let
  # Runs a command and, if it fails, keeps the window open to read the error.
  loading = pkgs.writeShellApplication {
    name = "lazy-loading";
    text = ''"$@" || read -rp "Failed. Press Enter to close. "'';
  };

  mkLazyDesktopItem = {
    exec,
    desktopName,
    ...
  } @ args:
    pkgs.makeDesktopItem (args
      // {
        exec = "${lib.getExe config.custom.defaultTerminal.package} --title \"Loading ${desktopName}\" -e ${lib.getExe loading} ${exec}";
      });

  # some-package -> Some Package
  titleCase = name: lib.concatMapStringsSep " " lib.toSentenceCase (lib.splitString "-" name);

  # The package's own desktop file can't be used, since reading it would need
  # the package built. This only looks at its metadata.
  desktopItem = pkg: let
    name = lib.getName pkg;
    overrides = config.custom.lazyDesktopItems.${name} or {};
  in
    lib.optional (overrides != null) (mkLazyDesktopItem ({
        inherit name;
        desktopName = titleCase name;
        comment = pkg.meta.description or null;
        icon = name;
        exec = "comma-bg ${name}";
      }
      // overrides));
in {
  options.custom = {
    lazyPackages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [];
      description = "Packages comma-bg builds when launched. Each gets a desktop entry.";
    };
    lazyDesktopItems = lib.mkOption {
      type = lib.types.attrsOf (lib.types.nullOr (lib.types.attrsOf lib.types.anything));
      default = {};
      description = ''
        makeDesktopItem arguments that override the generated desktop entry of
        a lazy package, by package name. null leaves the package without one.
      '';
    };
  };

  config = {
    # Without this chromium asks to unlock the keyring, which autologin leaves
    # locked. Only changes the wrapper, so the browser isn't rebuilt.
    nixpkgs.overlays = [
      (_final: prev: {
        ungoogled-chromium = prev.ungoogled-chromium.override {
          commandLineArgs = "--password-store=basic";
        };
      })
    ];

    # Only writes policies, doesn't install chromium.
    programs.chromium = {
      enable = true;
      extraOpts.PasswordManagerEnabled = false;
    };

    custom.lazyPackages = [
      pkgs.blender
      pkgs.audacity
      pkgs.pitivi
      pkgs.localsend
      pkgs.inkscape
      pkgs.ungoogled-chromium
    ];

    environment.systemPackages = lib.concatMap desktopItem config.custom.lazyPackages;
  };
}
