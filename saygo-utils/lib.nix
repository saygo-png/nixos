{
  niceHaskell,
  pkgs,
}: let
  inherit (pkgs) lib;

  fields = regex: lib.concatLists (lib.remove null (map (builtins.match regex) (lib.splitString "\n" (builtins.readFile ./saygo-utils.cabal))));

  executables = lib.listToAttrs (lib.zipListsWith lib.nameValuePair (fields "executable (.*)") (fields " *main-is: *(.*)"));

  source = files:
    lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.unions ([./saygo-utils.cabal] ++ files);
    };

  mkPackage = haskellPackages: args:
    niceHaskell.mkPackageNoIFD ({
        inherit haskellPackages;
        src = ./.;
        cabal2nix = ./cabal.nix;
      }
      // args);

  withProcess = src: haskellPackages:
    haskellPackages.extend (self: super: {
      shh = super.shh.override {
        process = self.mkDerivation {
          pname = "process";
          version = src.shortRev or "fork";
          inherit src;
          libraryHaskellDepends = with self; [base deepseq directory filepath os-string unix];
          libraryToolDepends = [pkgs.autoreconfHook];
          doCheck = false;
          license = lib.licenses.bsd3;
        };
      };
      shh-extras = pkgs.haskell.lib.compose.dontCheck super.shh-extras;
    });
in {
  inherit mkPackage;

  runtimeInputs =
    lib.concatMapStrings (name: "${name} ${lib.getBin pkgs.${name}}\n")
    (lib.unique (map lib.trim (lib.concatMap (lib.splitString ",") (fields " *x-runtime-inputs:(.*)"))));

  shellEnv = {
    haskellPackages,
    processSrc,
  }: let
    shellPackages = withProcess processSrc haskellPackages;
    ghcEnv = shellPackages.ghcWithPackages (p: [
      p.Glob
      p.PyF
      (mkPackage shellPackages {
        src = source [./src/Shhell/Direnv.hs ./src/Shhell/Prompt.hs ./src/Shhell/Use.hs];
        overrideCabal = {
          buildTarget = "lib:saygo-utils";
          allowInconsistentDependencies = true;
        };
      })
    ]);
  in {
    SHHELL_GHC_ENV = "${ghcEnv}";
    SHHELL_GHC_LIBDIR = "${ghcEnv}/lib/ghc-${haskellPackages.ghc.version}/lib";
    SHHELL_GHCI = "${pkgs.callPackage ./src/Shhell/nix/ghci.nix {hp = haskellPackages;}}/bin/ghc";
  };

  programs = {
    haskellPackages,
    env,
    shhell,
  }: let
    build = names: extra:
      mkPackage haskellPackages {
        src = source ([./src/Bin.hs] ++ map (name: ./. + "/${executables.${name}}") names ++ extra.files or []);
        overrideCabal = {
          pname = "saygo-utils-${lib.head names}";
          isLibrary = false;
          buildTarget = toString (map (name: "exe:${name}") names);
          env = env // extra.env or {};
        };
      };
    shhellPackage = build shhell.executables shhell;
  in
    lib.genAttrs (lib.attrNames executables) (name:
      if lib.elem name shhell.executables
      then shhellPackage
      else build [name] {});

  join = {
    programs,
    lazyPackages,
    lazyInstallable,
    passthru,
  }:
    pkgs.symlinkJoin {
      name = "saygo-utils";
      paths = lib.unique (lib.attrValues programs);
      nativeBuildInputs = lib.optional (lazyPackages != []) pkgs.makeWrapper;
      postBuild = lib.optionalString (lazyPackages != []) ''
        wrapProgram $out/bin/comma-bg --set COMMA_BG_LAZY_PACKAGES ${pkgs.writeText "lazy-packages.json" (builtins.toJSON (map (pkg: rec {
            name = lib.getName pkg;
            installable = "${lazyInstallable name}^${(lib.getBin pkg).outputName}";
            program = pkg.meta.mainProgram or name;
          })
          lazyPackages))}
      '';
      inherit passthru;
    };
}
