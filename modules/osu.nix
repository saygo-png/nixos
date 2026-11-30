{
  pkgs,
  mkLazyDesktopItem,
  ...
}: {
  custom.persist.home.directories = [".local/share/osu"];
  custom.allowedUnfreePkgs = [pkgs.osu-lazer-bin];
  custom.lazyPackages = [pkgs.osu-lazer-bin];
  environment.systemPackages = [
    (mkLazyDesktopItem {
      name = "osu";
      desktopName = "osu!";
      categories = ["Game"];
      exec = "comma-bg osu-lazer-bin";
    })
  ];
}
