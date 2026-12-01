{
  pkgs,
  inputs,
  ...
}: let
  # Not its flake's lib, which is built from another nixpkgs instance: that
  # evaluates stdenv and all the dependencies again.
  agentSandbox = import inputs.agent-sandbox {inherit pkgs;};
in {
  custom.allowedUnfreePkgs = [pkgs.claude-code];

  custom.persist.home.directories = [
    ".local/state/agent-sandbox"
    ".config/claude"
  ];

  environment.systemPackages = [
    (
      agentSandbox.mkSandbox {
        pkg = pkgs.claude-code;
        binName = "claude";
        outName = "claude-sandboxed";
        allowNix = true;
        allowUnixSockets = true;
        allowedPackages =
          agentSandbox.commonTools
          ++ [
            pkgs.cabal-install
            pkgs.ghc
            pkgs.hyperfine
            pkgs.nh
            pkgs.python3
            pkgs.fourmolu
            pkgs.moreutils
            pkgs.busybox
            pkgs.nix-tree
          ];
        rwDirs = ["$HOME/.config/claude"];
        roFiles = ["$HOME/.config/git/config"];
        env.CLAUDE_CONFIG_DIR = "$HOME/.config/claude";
      }
    )
  ];
}
