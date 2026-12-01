# Packages taken prebuilt from cache.nixos.org by their store paths in
# pins.json, so their derivations aren't evaluated. A pin is used only while it
# comes from the flake's current input. Otherwise the package is evaluated, with
# a warning. update-pins (saygo-utils) rewrites pins.json.
{
  lib,
  inputs,
  system,
}: let
  lock = lib.importJSON ./pins.json;
  gpuPkgs = inputs.nixpkgs-gpu.legacyPackages.${system};

  from = input: package: {inherit input package;};
  sources = pkgs: {
    # From nixpkgs-gpu, so they only change with its revision, which keeps the
    # shaders games compiled with them.
    mesa = from "nixpkgs-gpu" gpuPkgs.mesa;
    mesa32 = from "nixpkgs-gpu" gpuPkgs.pkgsi686Linux.mesa;
    proton-ge = from "nixpkgs-gpu" gpuPkgs.proton-ge-bin.steamcompattool;
    haskell-language-server = from "nixpkgs" pkgs.haskellPackages.haskell-language-server;
  };

  # Enough of a derivation for lib.getExe' and lib.getOutput.
  prebuilt = pin: {
    type = "derivation";
    outputSpecified = true;
    inherit (pin) name version;
    outPath = builtins.fetchClosure {
      fromStore = "https://cache.nixos.org";
      fromPath = /. + pin.path;
      inputAddressed = true;
    };
  };
in {
  packages = pkgs:
    lib.mapAttrs (name: source: let
      pin = lock.${name} or {};
    in
      if pin.input or null == inputs.${source.input}.narHash && pin.path or null != null
      then prebuilt pin
      else lib.warn "pin ${name} is outdated or not on the cache, so it's evaluated. Run update-pins." source.package)
    (sources pkgs);

  # What pins.json should have now, for update-pins.
  current = pkgs:
    lib.mapAttrs (_: source: {
      input = inputs.${source.input}.narHash;
      path = source.package.outPath;
      inherit (source.package) name;
      version = source.package.version or null;
    })
    (sources pkgs);
}
