# GHC with shhell's GHCi patches
{
  lib,
  hp,
}:
# Dynamic like the stock executable, so GHCi loads packages the same way.
hp.mkDerivation {
  pname = "ghc-bin";
  inherit (hp.ghc) version;
  src = "${hp.ghc.src}/ghc";
  patches = [
    # A command run with shh that fails has printed its own error, so GHCi
    # doesn't add shh's exception, like a shell.
    ../patches/ghci-shh-failures.patch
    # :forget takes names defined at the prompt out of scope, for :unuse.
    ../patches/ghci-forget.patch
  ];
  # GHC's build fills in this template; nothing else in it needs changing.
  prePatch = ''
    substitute ghc-bin.cabal.in ghc-bin.cabal \
      --replace-fail @ProjectVersionMunged@ ${hp.ghc.version} \
      --replace-fail @ProjectVersion@ ${hp.ghc.version}
  '';
  configureFlags = ["-finternal-interpreter"];
  isExecutable = true;
  enableSharedExecutables = true;
  license = lib.licenses.bsd3;
  mainProgram = "ghc";
}
