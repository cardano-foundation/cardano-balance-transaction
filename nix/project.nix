{ CHaP, indexState, pkgs, mkdocs, nodePackages, ... }:

let
  shell = { pkgs, ... }: {
    tools = {
      cabal = { index-state = indexState; };
      haskell-language-server = { index-state = indexState; };
      hoogle = { index-state = indexState; };
      fourmolu = { index-state = indexState; };
      hlint = { index-state = indexState; };
    };
    additional = hsPkgs:
      with hsPkgs; [
        cardano-ledger-alonzo.components.sublibs.testlib
        cardano-ledger-babbage.components.sublibs.testlib
        cardano-ledger-conway.components.sublibs.testlib
        cardano-ledger-mary.components.sublibs.testlib
      ];
    withHoogle = true;
    buildInputs = [
      pkgs.just
      pkgs.nixfmt-classic
      pkgs.shellcheck
      pkgs.mkdocs
      mkdocs.from-nixpkgs
      pkgs.haskellPackages.cabal-fmt
    ];
  };
  ciShell = { pkgs, ... }: {
    tools = {
      fourmolu = { index-state = indexState; };
      hlint = { index-state = indexState; };
    };
    withHoogle = false;
    buildInputs = [ pkgs.just pkgs.nixfmt-classic ];
  };

  mkProject = { lib, pkgs, ... }: {
    name = "cardano-balance-tx";
    src = ./..;
    compiler-nix-name = "ghc9123";
    inputMap = { "https://chap.intersectmbo.org/" = CHaP; };
    modules = [
      ({ lib, pkgs, ... }: {
        packages.cardano-crypto-praos.components.library.pkgconfig =
          lib.mkForce [[ pkgs.libsodium-vrf pkgs.secp256k1 ]];
        packages.cardano-crypto-class.components.library.pkgconfig =
          lib.mkForce [[ pkgs.libsodium-vrf pkgs.secp256k1 pkgs.libblst ]];
      })
    ];
  };

  project = pkgs.haskell-nix.cabalProject' mkProject;

in {
  devShells = {
    default = project.shellFor shell;
    ci = project.shellFor ciShell;
  };
  inherit project;
  packages.lib = project.hsPkgs.cardano-balance-tx.components.library;
  packages.unit-tests = project.hsPkgs.cardano-balance-tx.components.tests.unit;
  # The end-to-end tests, given the node and CLI they run.
  packages.e2e-tests = pkgs.writeShellApplication {
    name = "e2e-tests";
    text = ''
      exec ${project.hsPkgs.cardano-balance-tx.components.tests.e2e}/bin/e2e \
        ${nodePackages.cardano-node}/bin/cardano-node \
        ${nodePackages.cardano-cli}/bin/cardano-cli
    '';
  };
}
