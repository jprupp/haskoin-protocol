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
      url = "github:jprupp/haskoin-core/0ae3a00588f26055862e8fa0a06208f794659b98";
      flake = false;
    };
    # TEMPORARY: bytewise, from its branch first-release until it is on Hackage.
    bytewise = {
      url = "github:jprupp/bytewise/3fcf66a455f68fe3ec12b117da6f051521039504";
      flake = false;
    };
    murmur3 = {
      url = "github:jprupp/murmur3/3d74585a828e3591ceac3085e7be143c2b9950c7";
      flake = false;
    };
    secp256k1-haskell = {
      url = "github:jprupp/secp256k1-haskell/da72bd2700a07d8a3e2f3bf43ca09d993c97059f";
      flake = false;
    };
    warpy = {
      url = "github:jprupp/warpy/40e9c7b329ac0dc53554bead99d2dfa6b09ffff8";
      flake = false;
    };
    # a test library of haskoin-core, which its Nix expression names even
    # with its tests off
    testbed = {
      url = "github:jprupp/testbed/72d4463689d405a73a798aadb05620a32197803d";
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
