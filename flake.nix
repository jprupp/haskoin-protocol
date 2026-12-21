{
  description = "haskoin-protocol built with Nix, for its tests and documentation";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
    # haskoin-core 5 is not released: its master commit (see stack.yaml),
    # and the libraries of the owner at the commits that it pins
    haskoin-core = {
      url = "github:jprupp/haskoin-core/02dc916b1760f8f8ecad683de105506f9ab8e9e1";
      flake = false;
    };
    murmur3 = {
      url = "github:jprupp/murmur3/ff58a70e3914dde118fd1537ce0defb3d21fef9f";
      flake = false;
    };
    secp256k1-haskell = {
      url = "github:jprupp/secp256k1-haskell/ddde2cd669733c70e7beed25be17734c75504b0b";
      flake = false;
    };
    warpy = {
      url = "github:jprupp/warpy/d6a72ea6cb0f05ad1616aa33cb676c3a0f5406ff";
      flake = false;
    };
    # a test library of haskoin-core, which its Nix expression names even
    # with its tests off
    testbed = {
      url = "github:jprupp/testbed/166ec17d90a5c3183586526ddf9ee0110b22300a";
      flake = false;
    };
  };

  outputs =
    { self, nixpkgs, tools, haskoin-core, murmur3, secp256k1-haskell, warpy, testbed }:
    tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "haskoin-protocol";
    root = ./.;
    library = [ ./src ];
    tests = [ ./test ];
    perSystem = pkgs: {
      # Our own libraries, which nixpkgs lacks; no Hackage overrides.
      overlay = final: prev: {
        # cabal2nix takes the C library libsecp256k1 for the old Haskell
        # binding of that name: name it.
        secp256k1-haskell = final.callCabal2nix "secp256k1-haskell" secp256k1-haskell { secp256k1 = pkgs.secp256k1; };
        warpy = final.callCabal2nix "warpy" warpy { };
        murmur3 = final.callCabal2nix "murmur3" murmur3 { };
        testbed = final.callCabal2nix "testbed" testbed { };
        # its own tests run in its own repository
        haskoin-core = pkgs.haskell.lib.dontCheck (final.callCabal2nix "haskoin-core" haskoin-core { });
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
