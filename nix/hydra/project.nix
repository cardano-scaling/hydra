{ self, ... }: {
  perSystem = { compiler, inputMap, pkgs, localHaskellPackageNames, testSuitePackageNames, ... }:
    let
      mkProject = extraModules: pkgs.haskell-nix.project {
        src = pkgs.haskell-nix.haskellLib.cleanSourceWith {
          name = "hydra";
          src = self;
          filter = path: _type:
            # Blacklist of paths which do not affect the haskell build. The smaller
            # the resulting list of files is, the less likely we have redundant
            # rebuilds.
            builtins.all (x: baseNameOf path != x) [
              "flake.nix"
              "flake.lock"
              "nix"
              ".github"
              "demo"
              "docs"
              "sample-node-config"
              "spec"
              "testnets"
            ];
        };
        projectFileName = "cabal.project";
        # haskell.nix builds the Hooks setup in ghc-paths 0.1.0.13 with two
        # versions of Cabal, making Distribution.Simple ambiguous.
        cabalProjectLocal = "constraints: any.ghc-paths < 0.1.0.13";

        inherit inputMap;

        compiler-nix-name = compiler;

        modules = [
          # Miso 1.8 re-exports Data.Text.fromString since text 2.1.5.
          {
            packages.miso.postPatch = ''
              substituteInPlace src/Miso/Html/Types.hs \
                --replace-fail 'text . fromString' 'text . Data.String.fromString'
            '';
          }
          # Strip debugging symbols from exes (smaller closures)
          {
            # weeder (nix/coding-standards.nix) reads the `hie` output of every component of
            # every local package, so the set of packages writing HIE files has to track
            # localHaskellPackageNames exactly. Derived from it rather than repeated: a package
            # in that list and missing here fails weeder's *evaluation* with nothing but
            # "attribute 'hie' missing".
            packages = pkgs.lib.recursiveUpdate
              (pkgs.lib.genAttrs localHaskellPackageNames (_: { writeHieFiles = true; }))
              {
                hydra-node.dontStrip = false;
                hydra-tui.dontStrip = false;
                hydraw.dontStrip = false;
              };
          }
          # Cached Linux crem interfaces reference singletons-base definitions
          # absent from the cached dependency. This no-op hook changes the Nix
          # build key, rebuilding crem and its consumers with matching interfaces.
          # TODO: remove once the hydra-node testlib builds on Linux without it.
          (pkgs.lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
            packages.crem.preConfigure = ''
              # Rebuild crem against the current singletons-base interfaces.
            '';
          })
          # Use different static libs on darwin
          # TODO: Always use these?
          (pkgs.lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
            packages.hydra-node.ghcOptions = with pkgs; [
              "-L${lib.getLib static-gmp}/lib"
              "-L${lib.getLib static-libsodium-vrf}/lib"
              "-L${lib.getLib static-secp256k1}/lib"
              "-L${lib.getLib static-openssl}/lib"
              "-L${lib.getLib static-libblst}/lib"
              "-L${lib.getLib static-snappy}/lib"
            ];
          })
          # Always use static snappy (from overlay, see nix/static-libs.nix)
          {
            # XXX: Instead of patching to the static-snappy here for all binaries, we
            # could try have both static and dynamic libs in the pkgs.snappy
            # derivation? Using only the static libs in pkgs.snappy results in
            # libHSsnappy relocation / symbol not found errors.
            packages = {
              hydra-node.ghcOptions = [ "-L${pkgs.lib.getLib pkgs.static-snappy}/lib" ];
              hydra-tui.ghcOptions = [ "-L${pkgs.lib.getLib pkgs.static-snappy}/lib" ];
              hydra-chain-observer.ghcOptions = [ "-L${pkgs.lib.getLib pkgs.static-snappy}/lib" ];
              hydraw.ghcOptions = [ "-L${pkgs.lib.getLib pkgs.static-snappy}/lib" ];
              # Links hydra-node, so it needs the same static-snappy flag.
              head-state-viewer.ghcOptions = [ "-L${pkgs.lib.getLib pkgs.static-snappy}/lib" ];
            };
          }
          {
            # lib:ghc is a bit annoying in that it comes with it's own build-type:Custom, and then tries
            # to call out to all kinds of silly tools that GHC doesn't really provide.
            # For this reason, we try to get away without re-installing lib:ghc for now.
            reinstallableLibGhc = false;
          }
          # XXX: Fix missing dependency onto protobuf in the haskell.nix derivation
          {
            packages.proto-lens-protobuf-types.components.library.build-tools = [ pkgs.protobuf ];
            packages.proto-lens-etcd.components.library.build-tools = [ pkgs.protobuf ];
          }
          # Add etcd as build dependency of hydra-node (template haskell embedding not tracked by cabal)
          {
            packages.hydra-node.components.library.build-tools = [ pkgs.etcd_3_6 ];
          }
          # Add static sqlite as pkgconfig dependency for direct-sqlite (used by sqlite-simple).
          # Using the static variant ensures libsqlite3 is linked into the binary so that
          # Docker images do not need to ship the shared library at runtime.
          {
            packages.hydra-node.components.library.pkgconfig = [ [ pkgs.static-sqlite ] ];
          }
          # GHC 9.6.7's haddock panics with tyConStupidTheta on `type data`
          # declarations and DatatypeContexts types (GHC issue 25739, fixed in
          # 9.12.3). Skip haddocks for the affected upstream packages so
          # `withHoogle` can still index everything else. The list follows
          # cardano-node's nix/haskell.nix. hydra-cardano-api re-exports
          # Cardano.Api broadly, so it hits the same panic.
          {
            packages.basement.doHaddock = false;
            packages.cardano-api.doHaddock = false;
            packages.cardano-diffusion.doHaddock = false;
            packages.cardano-ledger-allegra.doHaddock = false;
            packages.cardano-ledger-alonzo.doHaddock = false;
            packages.cardano-ledger-api.doHaddock = false;
            packages.cardano-ledger-babbage.doHaddock = false;
            packages.cardano-ledger-conway.doHaddock = false;
            packages.cardano-ledger-core.doHaddock = false;
            packages.cardano-ledger-shelley.doHaddock = false;
            packages.cardano-protocol-tpraos.doHaddock = false;
            packages.fs-api.doHaddock = false;
            packages.ouroboros-consensus.doHaddock = false;
            packages.ouroboros-network.doHaddock = false;
            packages.plutus-core.doHaddock = false;
            packages.plutus-ledger-api.doHaddock = false;
            packages.unix-compat.doHaddock = false;
            packages.unix-time.doHaddock = false;
            packages.hydra-cardano-api.doHaddock = false;
          }
          # Make every test-suite write a JUnit report next to itself, so the
          # `checks.test-*` runs (nix/hydra/test-checks.nix) can hand one to
          # CI's report publisher. `testFlags` is read only by haskell.nix's
          # lib/check.nix, never by the component builder, so this does not
          # invalidate the test binaries already in the cachix. The path is
          # relative to the package directory, which is where check.nix runs.
          {
            packages = pkgs.lib.genAttrs testSuitePackageNames (_: {
              components.tests.tests.testFlags = [ "--xml=junit.xml" ];
            });
          }
        ] ++ extraModules;
      };

      # Native project, built with -Werror for our own packages. This is the
      # single warning gate for nix builds: `.#packages`, `.#devShells.*-tests`
      # and `.#checks` all share these derivations, so there is no separate
      # -Werror rebuild (cf. the old werrorwolf checks). Scoped per-package so
      # upstream dependencies keep coming from the binary cache. `cabal
      # build`/repl in the dev shell ignore these ghcOptions, so day-to-day
      # iteration stays lenient; `just lint` is the cabal-side -Werror gate.
      hsPkgs = mkProject [
        {
          packages = pkgs.lib.genAttrs localHaskellPackageNames (_: {
            ghcOptions = [ "-Werror" ];
          });
        }
      ];

      # Base project, no -Werror. Consumed only by packages.nix for the
      # musl/static cross build, so the static release stays lenient, matching
      # the previous werrorwolf scope. Dependency derivations are identical to
      # hsPkgs (the -Werror module only touches our own packages), so this does
      # not cause duplicate dependency builds.
      hsPkgsBase = mkProject [ ];

      # Profiled project for performance investigation. Only consumed by the
      # profiling shells in packages.nix, so nothing here is built unless
      # explicitly requested. -fprof-late adds cost centres after optimization
      # so profiles stay representative of the release build.
      hsPkgsProfiled = mkProject [
        {
          enableLibraryProfiling = true;
          packages.hydra-node.enableProfiling = true;
          packages.hydra-node.ghcOptions = [ "-fprof-late" ];
        }
        # The profiled binary is large enough that gold runs out of reach for
        # its AArch64 branch stubs ("Stub is too far away"). Link with bfd,
        # which handles long branches, on Linux only.
        (pkgs.lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
          packages.hydra-node.ghcOptions = [ "-optl-fuse-ld=bfd" ];
        })
      ];

    in
    {
      _module.args = { inherit hsPkgs hsPkgsBase hsPkgsProfiled; };
    };
}
