{
  lib,
  pkgs,
  system,
  saygoUtils,
  devEnvs,
  conUsername,
  ...
}: let
  shellPkg = lib.getExe' saygoUtils.programs.shhell "shhell";
in {
  environment.sessionVariables.SHHELL_DEV_ENVS = builtins.toFile "dev-envs.json" (builtins.toJSON (
    lib.mapAttrs (name: packages: {
      installable = "/etc/flake-src#devEnvs.${system}.${name}";
      packages = map lib.getName packages;
    })
    (devEnvs pkgs)
  ));

  custom.persist.home.cache.directories = [".config/haskeline" ".config/shhell" ".cache/shhell" ".cache/ghc-link-cache"];

  home-manager.users.${conUsername} = {
    programs.alacritty.settings.terminal.shell = lib.mkForce shellPkg;
  };
}
