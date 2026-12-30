{
  inputs = {
    CHaP = {
      url = "github:IntersectMBO/cardano-haskell-packages?ref=repo";
      flake = false;
    };
    selfci.url = "git+https://radicle.dpc.pw/z2tDzYbAXxTQEKTGFVwiJPajkbeDU.git";
    aiken.url = "github:aiken-lang/aiken/v1.1.24";
    cardano-node.url = "github:intersectmbo/cardano-node/11.2.1";
    # Only the hard-fork tests need a node that can produce Dijkstra blocks at PV 12.
    cardano-node-dijkstra = {
      url = "github:intersectmbo/cardano-node/12.0.1";
      inputs.cardano-dev.follows = "cardano-node/cardano-dev";
    };
    crem = {
      url = "github:cardano-scaling/crem";
      flake = false;
    };
    flake-parts.url = "github:hercules-ci/flake-parts";
    haskellNix.url = "github:input-output-hk/haskell.nix";
    hydra-coding-standards.url = "github:cardano-scaling/hydra-coding-standards/0.8.0";
    import-tree.url = "github:vic/import-tree";
    iohk-nix.url = "github:input-output-hk/iohk-nix";
    mithril.url = "github:input-output-hk/mithril/2630.0";
    nixpkgs.follows = "haskellNix/nixpkgs";
    nixpkgs-2411.url = "github:NixOS/nixpkgs/nixos-24.11";
    # For typst >= 0.14.1 only: the main pin's typst 0.14.0 emits the PDF
    # named-destination name tree unsorted (typst#7248), which kills internal
    # section links in spec-compliant viewers. Drop when the main nixpkgs pin
    # ships typst >= 0.14.1.
    nixpkgs-2511.url = "github:NixOS/nixpkgs/nixos-25.11";
    nix-npm-buildpackage.url = "github:serokell/nix-npm-buildpackage";
    process-compose-flake.url = "github:Platonic-Systems/process-compose-flake";
    rust-accumulator.url = "github:cardano-scaling/rust-accumulator";
    # Pinned to a tag rather than tracking the default branch, and sharing our
    # nixpkgs. 2.0.x is the first release whose build subprocess gets a stream
    # limit large enough not to crash nix-fast-build on a long build log line,
    # which otherwise leaves its exit code reporting success after failures.
    # Left to its own nixpkgs it wraps a nix (via nix-eval-jobs) newer than the
    # local nix daemon, which then warns about the missing
    # 'realisation-with-path-not-hash' feature on every build; following ours
    # keeps them compatible.
    nix-fast-build = {
      url = "github:Mic92/nix-fast-build/2.0.2";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    pumba.url = "github:noonio/pumba/noon/add-flake";
  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./nix);

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://cardano-scaling.cachix.org"
    ];
    extra-trusted-public-keys = [
      "cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "cardano-scaling.cachix.org-1:QNK4nFrowZ/aIJMCBsE35m+O70fV6eewsBNdQnCSMKA="
    ];
    allow-import-from-derivation = true;
  };
}
