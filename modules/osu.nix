{pkgs, ...}: {
  custom.persist.home.directories = [".local/share/osu"];
  custom.allowedUnfreePkgs = [pkgs.osu-lazer-bin];
  custom.lazyPackages = [pkgs.osu-lazer-bin];
  custom.lazyDesktopItems.osu-lazer-bin = {
    name = "osu";
    desktopName = "osu!";
    categories = ["Game"];
  };
}
