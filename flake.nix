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
    # haskoin-core 5 is not released: its commit on own-serial (see stack.yaml),
    # and the libraries of the owner at the commits that it pins
    haskoin-core = {
      url = "github:jprupp/haskoin-core/1407a58cd317c52bef25ad8ac4071c9b725a32ba";
      flake = false;
    };
    # TEMPORARY: bytewise, from its branch first-release until it is on Hackage.
    bytewise = {
      url = "github:jprupp/bytewise/fe45fa16a74f89222ec010f3986bed4ff486966f";
      flake = false;
    };
    murmur3 = {
      url = "github:jprupp/murmur3/da9625037629036d5673f15426356dda23fb75a1";
      flake = false;
    };
    secp256k1-haskell = {
      url = "github:jprupp/secp256k1-haskell/d6d745585d3fd6656b06782eefde4122a318f812";
      flake = false;
    };
    warpy = {
      url = "github:jprupp/warpy/037a8d709e2d33552dbf2177eae59708a44bea0a";
      flake = false;
    };
    # a test library of haskoin-core, which its Nix expression names even
    # with its tests off
    testbed = {
      url = "github:jprupp/testbed/365615f756d9a3f7bfa3cc22fd786b8ec8286429";
      flake = false;
    };
  };

  outputs =
    { self, nixpkgs, tools, bytewise, haskoin-core, murmur3, secp256k1-haskell, warpy, testbed }:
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
        bytewise = final.callCabal2nix "bytewise" bytewise { };
        murmur3 = final.callCabal2nix "murmur3" murmur3 { };
        testbed = final.callCabal2nix "testbed" testbed { };
        # its own tests run in its own repository
        haskoin-core = pkgs.haskell.lib.dontCheck (final.callCabal2nix "haskoin-core" haskoin-core { });
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
