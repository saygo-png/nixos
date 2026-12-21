{
  lib,
  pkgs,
  config,
  inputs,
  saygoUtils,
  conHost,
  conFlakePath,
  ...
}: {
  # Built once, from the system's pkgs, for every module that uses it. Taking
  # self.packages instead evaluates it a second time, on another nixpkgs.
  # Modules that need one program should take it from saygoUtils.programs,
  # which doesn't change with lazyPackages.
  _module.args.saygoUtils = pkgs.callPackage (lib.my.relativeToRoot "saygo-utils") {
    niceHaskell = inputs.niceHaskell.lib.forPkgs pkgs;
    processSrc = inputs.process;
    inherit (config.custom) lazyPackages;
    # Not using `self` here to avoid rebuilds on all changes.
    lazyInstallable = name: "/etc/flake-src#lazyPackages.${conHost}.${name}";
  };

  custom.lazyPackages = [
    (lib.my.mkChromiumKiosk pkgs {
      name = "hordes-kiosk";
      url = "https://hordes.io";
    })
  ];

  custom.persist.home.directories = [".TrenchBroom"];

  custom.lazyDesktopItems.hordes-kiosk = {
    desktopName = "Hordes.io Kiosk";
    comment = "Launch Hordes.io in fullscreen kiosk mode";
    categories = ["Game" "Network"];
  };

  environment.systemPackages = [
    (
      pkgs.appimageTools.wrapType2 rec {
        pname = "trenchbroom";
        version = "v2026.2";
        src = "${pkgs.fetchzip {
          url = "https://github.com/TrenchBroom/TrenchBroom/releases/download/${version}/TrenchBroom-Linux-x86_64-${version}-Release.zip";
          hash = "sha256-7YIon2C0sLi0dDD3oJJbRuP7F0JzHjWtD1eqwZKdwmk=";
        }}/TrenchBroom.AppImage";
        extraInstallCommands = ''
          mkdir -p $out/share
          cp -r ${pkgs.appimageTools.extract {inherit pname version src;}}/usr/share/{applications,icons,mime} $out/share
        '';
      }
    )

    saygoUtils

    (pkgs.writeShellApplication {
      name = "nrepl";
      runtimeInputs = with pkgs; [coreutils];
      text = ''
        if [[ -f repl.nix ]]; then
          nix repl --arg host '"${conHost}"' --file ./repl.nix "$@"
        elif [[ -f ./nix-meta/repl.nix ]]; then
          nix repl --arg host '"${conHost}"' --file ./nix-meta/repl.nix "$@"
        elif [[ -f ./flake.nix ]]; then
          nix repl .
        else
          nix repl --arg host '"${conHost}"' --file ${conFlakePath}/repl.nix "$@"
        fi
      '';
    })

    (let
      connection-test = pkgs.writeShellApplication {
        name = "connection-test";
        runtimeInputs = [pkgs.curl pkgs.libnotify];
        text = ''
          for url in https://www.google.com/ https://www.duck.com/ https://www.cloudflare.com/; do
            curl --silent --head "$url" > /dev/null &
          done
          # Connected as soon as one of them answers.
          for _ in 1 2 3; do
            if wait -n; then
              kill %1 %2 %3 2> /dev/null || true
              echo "Connected to internet"
              notify-send "Connected to internet"
              exit
            fi
          done
          echo "No internet connection"
        '';
      };
    in
      pkgs.writeShellApplication {
        name = "connection-tester";
        runtimeInputs = [pkgs.procps];
        text = ''
          watch -n 0.5 ${lib.getExe connection-test}
        '';
      })
  ];
}
