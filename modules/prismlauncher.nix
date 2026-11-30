{
  pkgs,
  mkLazyDesktopItem,
  ...
}: {
  custom.lazyPackages = [
    (pkgs.prismlauncher.override {
      jdks = [
        pkgs.temurin-jre-bin-8
        pkgs.temurin-jre-bin-17
        pkgs.temurin-jre-bin-21
        pkgs.temurin-jre-bin-25
      ];
    })
  ];
  environment.systemPackages = [
    (mkLazyDesktopItem {
      name = "prismlauncher";
      desktopName = "Prism Launcher";
      categories = ["Game"];
      exec = "comma-bg prismlauncher";
    })
  ];
}
