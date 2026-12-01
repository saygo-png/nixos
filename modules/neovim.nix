{
  lib,
  pins,
  pkgs,
  config,
  inputs,
  conUsername,
  ...
}: let
  neovimConfig = inputs.neovim-config;

  # neovim-config's lib.mkNeovim, with HLS from nix-meta/pins.nix.
  neovim =
    (neovimConfig.inputs.nixvim.lib.evalNixvim {
      modules = [
        "${neovimConfig}/config"
        {nixpkgs.pkgs = pkgs;}
        {
          plugins.haskell-tools.hlsPackage = lib.mkForce (pkgs.callPackage "${neovimConfig}/config/pkgs/slim-hls.nix" {
            inherit (pkgs.haskellPackages) ghc;
            inherit (pins) haskell-language-server;
          });
        }
      ];
      extraSpecialArgs.inputs = neovimConfig.inputs;
    }).config.build.package;
in {
  environment.systemPackages = [neovim];

  custom.persist.home.cache.directories = [
    ".config/nvim/after/syntax"
  ];

  environment.variables = rec {
    EDITOR = "nvim";
    VISUAL = EDITOR;
    SUDO_EDITOR = EDITOR;
  };

  home-manager.users.${conUsername} = {
    programs.neovide = {
      enable = true;
      settings = {
        fork = true;
        vsync = false;
        font = {
          normal = ["${config.stylix.fonts.monospace.name}"];
          size = lib.mkForce 13;
        };
      };
    };

    home = {
      shellAliases."neov" = "neovide";
      packages = [pkgs.tree-sitter];
    };

    stylix.targets.nixvim.enable = false;
  };
}
