{
  pkgs,
  inputs,
  system,
  ...
}: {
  custom.allowedUnfreePkgs = [pkgs.claude-code];

  custom.persist.home.directories = [
    ".local/state/agent-sandbox"
    ".config/claude"
  ];

  environment.systemPackages = [
    (
      inputs.agent-sandbox.lib.${system}.mkSandbox {
        pkg = pkgs.claude-code;
        binName = "claude";
        outName = "claude-sandboxed";
        allowNix = true;
        allowUnixSockets = true;
        allowedPackages =
          inputs.agent-sandbox.lib.${system}.commonTools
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
