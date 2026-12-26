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
    # haskoin-core 5 is not released: its commit on master (see stack.yaml),
    # and the libraries of the owner at the commits that it pins
    haskoin-core = {
      url = "github:jprupp/haskoin-core/404637d62a2041142754d22357c0299e4216b4b8";
      flake = false;
    };
    # TEMPORARY: bytewise, from its master until it is on Hackage.
    bytewise = {
      url = "github:jprupp/bytewise/cd07ecdc6c05714a00aa9627bf8fa719561c0c48";
      flake = false;
    };
    murmur3 = {
      url = "github:jprupp/murmur3/3efcd8219160793aa229c207e7e624809df1a8da";
      flake = false;
    };
    secp256k1-haskell = {
      url = "github:jprupp/secp256k1-haskell/1a9ccad67f91fb8dd04171ad297a79c71558ad36";
      flake = false;
    };
    warpy = {
      url = "github:jprupp/warpy/f689ee577f699272eba37474fb4be48b81acc625";
      flake = false;
    };
    # a test library of haskoin-core, which its Nix expression names even
    # with its tests off
    testbed = {
      url = "github:jprupp/testbed/90997e00be94abf22e39493ec875cdff1e096160";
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
