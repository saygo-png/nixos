{
  description = "NixOS config flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    # Mesa and GE-Proton, see nix-meta/pins.nix.
    nixpkgs-gpu.url = "github:nixos/nixpkgs/d4f25a3e562008648d45bcf2d70bcc7422cad84e";
    # nixpkgs-unstable-frozen.url = "github:nixos/nixpkgs/29916453413845e54a65b8a1cf996842300cd299";

    # Used for faster niri builds.
    crane.url = "github:ipetkov/crane";

    agent-sandbox = {
      url = "github:archie-judd/agent-sandbox.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };

    neovim-config = {
      url = "github:saygo-png/neovim-config";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
        systems.follows = "systems";
        nixvim.inputs.flake-parts.follows = "flake-parts";
      };
    };

    systems = {
      url = "path:./nix-meta/systems.nix";
      flake = false;
    };

    process = {
      url = "github:saygo-png/process/sayfork";
      flake = false;
    };

    niceHaskell = {
      url = "github:saygo-png/nice-nixpkgs-haskell";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        treefmt-nix.follows = "treefmt-nix";
      };
    };

    nixos-hardware = {
      url = "github:nixos/nixos-hardware";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    impermanence = {
      url = "github:nix-community/impermanence";
      inputs = {
        nixpkgs.follows = "";
        home-manager.follows = "";
      };
    };

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    drugtracker2 = {
      url = "github:saygo-png/drugTracker2";
      inputs = {
        treefmt-nix.follows = "treefmt-nix";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        niceHaskell.follows = "niceHaskell";
      };
    };

    saywallpaper = {
      url = "github:saygo-png/Saywallpaper";
      inputs = {
        treefmt-nix.follows = "treefmt-nix";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        niceHaskell.follows = "niceHaskell";
      };
    };

    saybar = {
      url = "github:saygo-png/saybar";
      inputs = {
        treefmt-nix.follows = "treefmt-nix";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        niceHaskell.follows = "niceHaskell";
        hs-bindgen.inputs.flake-parts.follows = "flake-parts";
      };
    };

    stylix = {
      url = "github:danth/stylix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
        flake-parts.follows = "flake-parts";

        nur.follows = "";
        base16-fish.follows = "";
        base16-helix.follows = "";
        base16-vim.follows = "";
        firefox-gnome-theme.follows = "";
        tinted-kitty.follows = "";
        tinted-schemes.follows = "";
        tinted-tmux.follows = "";
        tinted-zed.follows = "";
        gnome-shell.follows = "";
      };
    };

    zlequalizer = {
      url = "github:saygo-png/ZLEqualizer-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    gruvbox-vesktop = {
      url = "github:shvedes/discord-gruvbox";
      flake = false;
    };

    firefox-addons = {
      url = "gitlab:rycee/nur-expressions?dir=pkgs/firefox-addons";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Chromium extensions, see modules/chromium.nix.
    ublock = {
      url = "github:gorhill/uBlock";
      flake = false;
    };

    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = {
    self,
    nixpkgs,
    systems,
    ...
  } @ inputs: let
    inherit (nixpkgs) lib;
    inherit (builtins) filter;

    eachSystem = lib.genAttrs (import systems);
    pkgsFor = nixpkgs.legacyPackages;

    # pkgs-frozen = eachSystem (system: import inputs.nixpkgs-unstable-frozen {inherit system;});
    treefmtEval = eachSystem (system: inputs.treefmt-nix.lib.evalModule pkgsFor.${system} ./nix-meta/treefmt.nix);

    pinsLib = import ./nix-meta/pins.nix {
      inherit lib inputs;
      system = "x86_64-linux";
    };

    devEnvs = pkgs: {
      typst = [pkgs.typst pkgs.tinymist];
    };

    commonSpecialArgs = system: {
      inherit inputs self system devEnvs;
      # pkgs-frozen = pkgs-frozen.${system};
      lib = lib.extend (final: _: {my = import ./modules/lib.nix {lib = final;};});
    };

    commonModules = [
      ({pkgs, ...}: {_module.args.pins = pinsLib.packages pkgs;})
      inputs.disko.nixosModules.disko
      inputs.impermanence.nixosModules.impermanence
      {
        options.warnings = lib.mkOption {
          apply = filter (w: !(lib.hasInfix "If multiple of these password options are set at the same time" w));
        };
      }
    ];

    mkSystem = name: uniqueModules:
      lib.nixosSystem rec {
        system = "x86_64-linux";
        specialArgs =
          {
            conHost = name;
            conUsername = "samsepi0l";
            conHome = "/home/samsepi0l";
            conFlakePath = "/home/samsepi0l/nixos";
          }
          // commonSpecialArgs system;
        modules =
          [
            ./configuration.nix
            (./hosts + "/${name}/${name}.nix")
            (./hosts + "/${name}/disko-config.nix")
            (./hosts + "/${name}/hardware-configuration.nix")
          ]
          ++ commonModules ++ uniqueModules;
      };

    mkInstall = host: let
      hostName = host._module.specialArgs.conHost;
    in
      lib.nixosSystem {
        inherit (host.pkgs.stdenv.hostPlatform) system;
        specialArgs = host._module.specialArgs // {conHost = "install-${hostName}";};
        modules =
          [
            (./hosts + "/${hostName}/install.nix")
            (./hosts + "/${hostName}/hardware-configuration.nix")
            (./hosts + "/${hostName}/disko-config.nix")
          ]
          ++ commonModules;
      };
  in {
    formatter = eachSystem (system: treefmtEval.${system}.config.build.wrapper);

    packages = eachSystem (
      system: {
        saygo-utils =
          pkgsFor.${system}.callPackage ./saygo-utils
          {
            niceHaskell = inputs.niceHaskell.outputs.niceHaskell.${system};
            processSrc = inputs.process;
          };
      }
    );

    devShells = eachSystem (
      system: let
        pkgs = pkgsFor.${system};
        # The GHC saygo-utils is built with, see packages above.
        hPkgs = pkgs.haskellPackages;
      in {
        haskellShell = pkgs.mkShell {
          inputsFrom = [self.packages.${system}.saygo-utils.env];
          env = {RUNTIME_INPUTS = self.packages.${system}.saygo-utils.runtimeInputs;} // self.packages.${system}.saygo-utils.shellEnv;
          buildInputs = [pkgs.zlib];
          # Not haskell-language-server: it puts a GHC without the packages
          # first on PATH. The editor brings its own, see modules/neovim.nix.
          packages = [hPkgs.cabal-install];
        };
      }
    );

    apps = eachSystem (
      system:
        lib.mapAttrs (name: drv: {
          type = "app";
          program = "${drv}/bin/${name}";
          meta.description = "Utility";
        })
        self.packages.${system}.saygo-utils.programs
    );

    checks = eachSystem (system: {formatting = treefmtEval.${system}.config.build.check self;});

    devEnvs = eachSystem (system: let
      pkgs = pkgsFor.${system};
      mkEnvs = lib.mapAttrs (name: paths:
        pkgs.buildEnv {
          name = "dev-env-${name}";
          inherit paths;
        });
    in
      mkEnvs (devEnvs pkgs));

    # For update-pins.
    pins = pinsLib.current self.nixosConfigurations.pc.pkgs;

    # What comma-bg evaluates and builds when it launches a lazy package.
    lazyPackages =
      lib.mapAttrs (_: host: lib.listToAttrs (map (pkg: lib.nameValuePair (lib.getName pkg) pkg) host.config.custom.lazyPackages))
      self.nixosConfigurations;

    nixosConfigurations = rec {
      install-pc = mkInstall pc;
      pc = mkSystem "pc" [
        inputs.nixos-hardware.nixosModules.common-pc
        inputs.nixos-hardware.nixosModules.common-pc-ssd
        inputs.nixos-hardware.nixosModules.common-cpu-amd
        inputs.nixos-hardware.nixosModules.common-gpu-amd
      ];

      install-thinkpad = mkInstall thinkpad;
      thinkpad = mkSystem "thinkpad" [
        inputs.nixos-hardware.nixosModules.lenovo-thinkpad-x270
        inputs.nixos-hardware.nixosModules.common-pc-laptop-ssd
      ];
    };
  };
}
