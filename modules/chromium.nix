{
  lib,
  pkgs,
  inputs,
  ...
}: let
  mozilla = import "${inputs.firefox-addons}/../../lib/mozilla.nix" {inherit lib;};
  addons = pkgs.callPackage inputs.firefox-addons {buildMozillaXpiAddon = mozilla.mkBuildMozillaXpiAddon {inherit (pkgs) fetchurl stdenv;};};

  ublockSettings.toOverwrite = {
    filters = [
      # Filter members only shilling
      ''www.youtube.com##:is(ytd-rich-item-renderer,yt-lockup-view-model):has(.ytBadgeShapeMembership,[aria-label="Vain jäsenille"],[d^="M6 .5a5.5 5.5"])''
      ''www.youtube.com##ytd-rich-item-renderer:has([d^="M6 .5a5.5 5.5"])''
      ''www.youtube.com##:is(ytd-rich-item-renderer):has(.ytBadgeShapeIcon,[ytBadgeShapeText="Vain jäsenille"])''
    ];
    filterLists = [
      "FIN-0"
      "POL-0"
      "POL-3"
      "plowe-0"
      "easylist"
      "block-lan"
      "urlhaus-1"
      "dpollock-0"
      "easyprivacy"
      "user-filters"
      "easylist-chat"
      "fanboy-social"
      "adguard-mobile"
      "adguard-social"
      "ublock-badware"
      "ublock-filters"
      "ublock-privacy"
      "ublock-unbreak"
      "adguard-cookies"
      "adguard-generic"
      "adguard-widgets"
      "curben-phishing"
      "ublock-annoyances"
      "ublock-quick-fixes"
      "ublock-experimental"
      "adguard-spyware-url"
      "easylist-annoyances"
      "easylist-newsletters"
      "fanboy-cookiemonster"
      "adguard-popup-overlays"
      "easylist-notifications"
      "ublock-cookies-adguard"
      "ublock-cookies-easylist"
      "adguard-other-annoyances"
      "fanboy-thirdparty_social"
      "adguard-mobile-app-banners"
      "https://raw.githubusercontent.com/i5heu/ublock-hide-yt-shorts/master/list.txt"
      "https://raw.githubusercontent.com/DandelionSprout/adfilt/master/BrowseWebsitesWithoutLoggingIn.txt"
    ];
  };

  # An unpacked extension gets its ID from its path, unless the manifest has a
  # key. The key can be any bytes, so it's the name, which keeps the ID (and the
  # extension's saved data) the same across updates.
  mkExtension = name: src:
    pkgs.runCommand "chromium-extension-${name}" {nativeBuildInputs = [pkgs.jq];} ''
      cp -rL --no-preserve=mode ${src} $out
      jq --arg name ${name} '.key = ($name | @base64)' ${src}/manifest.json > $out/manifest.json
    '';

  mkManifest = manifest: pkgs.writeTextDir "manifest.json" (builtins.toJSON manifest);

  extensions = lib.mapAttrs mkExtension {
    # Policies can configure it too, but chromium hands them over seconds after
    # ublock has started and looked for them. So they go where it looks first.
    ublock-origin = pkgs.runCommand "ublock-origin-chromium" {nativeBuildInputs = [pkgs.python3];} ''
      cp -r --no-preserve=mode ${inputs.ublock} source
      cd source
      # Don't bundle filter lists, ublock downloads them by itself.
      sed -i '/ASSETS_/d' tools/make-assets.sh
      bash tools/make-chromium.sh

      cp -r --no-preserve=mode dist/build/uBlock0.chromium $out
      substituteInPlace $out/js/vapi-background.js --replace-fail \
        "await vAPI.storage.get('cachedManagedStorage') || {}" \
        ${lib.escapeShellArg "{ cachedManagedStorage: ${builtins.toJSON ublockSettings} }"}
    '';

    # The firefox package, it only differs from the chrome one in the manifest.
    sponsorblock = pkgs.runCommand "sponsorblock" {nativeBuildInputs = [pkgs.unzip];} ''
      unzip -q ${addons.sponsorblock.src} -d $out
    '';

    # Same colors as the gruvbox-dark-theme addon for firefox.
    gruvbox-dark-theme = mkManifest {
      manifest_version = 3;
      name = "Gruvbox Dark";
      version = "1.0";
      theme.colors = lib.mapAttrs (_: hex:
        map (at: lib.fromHexString (builtins.substring at 2 hex)) [0 2 4]) {
        frame = "1d2021";
        frame_inactive = "282828";
        background_tab = "1d2021";
        background_tab_inactive = "282828";
        toolbar = "282828";
        toolbar_text = "ebdbb2";
        toolbar_button_icon = "ebdbb2";
        tab_text = "ebdbb2";
        tab_background_text = "d5c4a1";
        tab_background_text_inactive = "d5c4a1";
        bookmark_text = "ebdbb2";
        omnibox_background = "3c3836";
        omnibox_text = "d5c4a1";
        ntp_background = "32302f";
        ntp_text = "ebdbb2";
      };
    };
  };

  flags = [
    # Otherwise it asks to unlock the keyring, which autologin leaves locked.
    "--password-store=basic"
    "--load-extension=${lib.concatStringsSep "," (lib.attrValues extensions)}"

    # Don't add --no-first-run, chromium ignores initialPrefs with it.
    "--no-default-browser-check"

    # Ungoogled chromium turns translation off unless it's given the server.
    # It's only used from the right click menu, it doesn't offer it by itself.
    "--translate-script-url=https://translate.googleapis.com/translate_a/element.js"
    "--translate-security-origin=https://translate.googleapis.com/"

    # Niri closes windows, and there's only one profile.
    "--hide-window-buttons"
    "--show-avatar-button=never"
    # Ctrl+W or middle click closes tabs.
    "--hide-tab-close-buttons"

    # Prefer dark theme
    "--force-dark-mode"

    # Disable middle click paste
    "--blink-settings=middleClickPasteAllowed=false"

    # Disable/lessen some aggressive caching that I don't need:
    # processes started before they're needed, and pages kept alive for going back.
    "--disable-features=SpareRendererForSitePerProcess,PreloadTopChromeWebUI"
    "--disable-back-forward-cache"

    # I'm not disabled i don't need this.
    "--disable-renderer-accessibility"
  ];
in {
  custom.persist.home.cache.directories = [".config/chromium"];

  # Only changes the wrapper, so the browser isn't rebuilt.
  nixpkgs.overlays = [
    (_final: prev: {
      ungoogled-chromium =
        (prev.ungoogled-chromium.override {
          commandLineArgs = lib.concatStringsSep " " flags;
        }).overrideAttrs (old: {
          # Translation needs some key to be set, but google doesn't check it.
          buildCommand =
            old.buildCommand
            + ''
              wrapProgram $out/bin/chromium --set-default GOOGLE_API_KEY unused
            '';
        });
    })
  ];

  environment.systemPackages = [pkgs.ungoogled-chromium];

  # Only writes policies, doesn't install chromium.
  # Policies: https://chromeenterprise.google/policies
  programs.chromium = {
    enable = true;
    # Only read when the profile is created.
    initialPrefs = {
      # Without it unpacked manifest v2 extensions are disabled, so ublock origin.
      extensions.ui.developer_mode = true;
      # Tabs on the side, so only the url bar is on top.
      vertical_tabs.enabled = true;
    };

    defaultSearchProviderEnabled = true;
    defaultSearchProviderSearchURL = "https://www.google.com/search?q={searchTerms}";

    extraOpts = {
      DefaultSearchProviderName = "Google";
      DefaultSearchProviderKeyword = "google";
      SearchSuggestEnabled = false;
      # Type the shortcut and press space or tab.
      SiteSearchSettings =
        lib.mapAttrsToList (shortcut: {
          name,
          url,
        }: {
          inherit shortcut name url;
        }) {
          "ddg" = {
            name = "DuckDuckGo";
            url = "https://duckduckgo.com/?q={searchTerms}";
          };
          "!np" = {
            name = "NixOS Packages";
            url = "https://search.nixos.org/packages?channel=unstable&query={searchTerms}";
          };
          "!no" = {
            name = "NixOS Options";
            url = "https://search.nixos.org/options?channel=unstable&query={searchTerms}";
          };
          "!ng" = {
            name = "Noogle.dev";
            url = "https://noogle.dev/q?term={searchTerms}";
          };
          "!hm" = {
            name = "Home Manager Options";
            url = "https://home-manager-options.extranix.com/?query={searchTerms}";
          };
        };

      # Restore previous session
      RestoreOnStartup = 1;

      # Style
      BookmarkBarEnabled = false;

      # Performance
      # Unload inactive tabs, as early as it can.
      HighEfficiencyModeEnabled = true;
      MemorySaverModeSavings = 2;

      # I don't need these. Ungoogled chromium already turns off autofill,
      # password saving, preloading, background mode, lens and AI.
      # Cast
      EnableMediaRouter = false;
      # Sharing menu and QR codes
      DesktopSharingHubEnabled = false;
      BrowserGuestModeEnabled = false;
      BrowserAddPersonEnabled = false;
      # Grouped history
      HistoryClustersVisible = false;
      PromotionsEnabled = false;
      UserFeedbackAllowed = false;
      # 2 = blocked
      DefaultGeolocationSetting = 2;
      AutoplayAllowed = false;

      ManagedBookmarks = let
        mkBookmarkFolder = name: children: {inherit name children;};
        mkBookmark = name: url: {
          inherit name;
          url = "https://" + url;
        };
      in [
        {toplevel_name = "nixos config";}
        {
          name = "YT shorts player to normal";
          url = ''javascript:(function(){const match=window.location.href.match(/^https?:\/\/(www\.)?youtube\.com\/shorts\/([a-zA-Z0-9_-]+)$/);if(match){window.location.href=%27https://www.youtube.com/watch?v=%27+match[2];}})();'';
        }
        (mkBookmark "my issues" "github.com/saygo-png/nixos/issues")
        (mkBookmark "nixos options" "search.nixos.org/options?")
        (mkBookmark "nix packages" "search.nixos.org/packages")
        (mkBookmark "nix pr tracker" "nixpk.gs/pr-tracker.html")
        (mkBookmark "hm options" "home-manager-options.extranix.com")
        (mkBookmark "nixpkgs docs" "nixos.org/manual/nixpkgs/unstable")
        (mkBookmark "stylix docs" "stylix.danth.me")
        (mkBookmark "nixvim docs" "nix-community.github.io/nixvim")
        (mkBookmarkFolder "haskell" [
          (mkBookmark "haskell symbols" "github.com/takenobu-hs/haskell-symbol-search-cheatsheet")
        ])
        (mkBookmarkFolder "resources" [
          (mkBookmark "free icons" "feathericons.com/")
        ])
        (mkBookmarkFolder "eso" [
          (mkBookmark "warden build" "eso.justlootit.com/eso-builds/warden/warden-healer-eso")
        ])
        (mkBookmarkFolder "knitting" [
          (mkBookmark "hat" "bhookedcrochet.com/2022/03/18/everyday-rib-knit-hat")
        ])
        (mkBookmarkFolder "misc" [
          (mkBookmark "white page" "saygo-png.github.io/white-page")
        ])
      ];
    };
  };
}
