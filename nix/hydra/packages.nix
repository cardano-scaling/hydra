# A set of buildables we typically build for releases

{ self, ... }: {
  perSystem = { pkgs, system, lib, asZip, hsPkgs, hsPkgsBase, hsPkgsProfiled, hydraTestRuntime, ... }: {
    packages =
      let
        # Creates a fixed length string by padding with given filler as suffix.
        padSuffix = width: filler: str:
          let
            strw = lib.stringLength str;
            reqWidth = width - (lib.stringLength filler);
          in
          assert lib.assertMsg (strw <= width)
            "padSuffix: requested string length (${toString width}) must not be shorter than actual length (${toString strw})";
          if strw == width then str else padSuffix reqWidth filler str + filler;

        paddedRevision = padSuffix 40 " " (self.rev or "dirty");

        # Placeholder used to 'embedRevision'. See also hydra-prelude/cbits/revision.c
        placeholder = "0000000001000000000100000000010000000001";

        # Takes a derivation with a single executable and embeds the given revision
        # into this executable.
        embedRevision = drv: exe: rev:
          assert lib.assertMsg
            (lib.stringLength placeholder == lib.stringLength rev)
            "Mismatching length of placeholder (${placeholder}) and rev (${rev})";

          # Using mkDerivation instead of runCommand to make sure to use the same
          # stdenv as the original drv (important to determine targetPlatform).
          drv.stdenv.mkDerivation {
            name = "${exe}";
            buildInputs = pkgs.lib.optionals pkgs.stdenv.isDarwin [ pkgs.cctools ];
            phases = [ "buildPhase" ] ++ pkgs.lib.optionals pkgs.stdenv.isDarwin [ "postFixup" ];
            buildPhase = ''
              set -e

              echo "Patching embedded git revision in ${exe} to ${rev} ..."

              mkdir -p $out/bin
              occ=$(grep -c -a ${placeholder} ${drv}/bin/${exe} || true)
              if [[ "$occ" = "1" ]]; then
                sed 's/${placeholder}/${rev}/' ${drv}/bin/${exe} > $out/bin/${exe}
                chmod +x $out/bin/${exe}
              else
                echo "Warning: placeholder occurrence count=$occ in ${drv}/bin/${exe}; keeping original binary without embedding revision" >&2
                cp ${drv}/bin/${exe} $out/bin/${exe}
                chmod +x $out/bin/${exe}
              fi
            '';
            postFixup = pkgs.lib.optionalString pkgs.stdenv.isDarwin ''
              if file "$out/bin/${exe}" | grep -q 'Mach-O'; then
                install_name_tool -add_rpath ${pkgs.zlib}/lib $out/bin/${exe}
                install_name_tool -add_rpath ${pkgs.lmdb}/lib $out/bin/${exe}
                install_name_tool -add_rpath ${pkgs.libcxx}/lib $out/bin/${exe}
                install_name_tool -add_rpath ${pkgs.libiconv}/lib $out/bin/${exe}
                install_name_tool -add_rpath ${pkgs.libffi}/lib $out/bin/${exe}
              else
                echo "Skipping install_name_tool: $out/bin/${exe} is not a Mach-O file" >&2
              fi
            '';
          };

        nativePkgs = hsPkgs;
        # Allow reinstallation of terminfo as it's not installed with cross compilers.
        # Derive from hsPkgsBase (no -Werror) so the static release stays lenient.
        patchedForCrossProject = hsPkgsBase.appendModule
          ({ lib, ... }: { options.nonReinstallablePkgs = lib.mkOption { apply = lib.remove "terminfo"; }; });
        musl64Pkgs = patchedForCrossProject.projectCross.musl64.hsPkgs;

        # Define static packages conditionally
        staticPackages = lib.optionalAttrs (system == "x86_64-linux") {
          hydra-node-static = embedRevision
            musl64Pkgs.hydra-node.components.exes.hydra-node
            "hydra-node"
            paddedRevision;


          release-static = asZip
            { name = "hydra-${pkgs.stdenv.hostPlatform.system}"; }
            [ staticPackages.hydra-node-static staticPackages.hydra-tui-static ];

          hydra-chain-observer-static = embedRevision
            musl64Pkgs.hydra-chain-observer.components.exes.hydra-chain-observer
            "hydra-chain-observer"
            paddedRevision;

          hydra-tui-static = embedRevision
            musl64Pkgs.hydra-tui.components.exes.hydra-tui
            "hydra-tui"
            paddedRevision;

          hydraw-static = musl64Pkgs.hydraw.components.exes.hydraw;
        };

        # The suites that also run as cached `checks.test-*`; their tools
        # and env come from nix/hydra/test-runtime.nix so the shell and the
        # check cannot drift. hydra-cluster and hydra-tui are spelled out
        # below instead: they have no run check, and they need the
        # revision-embedded executables.
        mkTestShell = name:
          let cfg = hydraTestRuntime.${name}; in
          pkgs.mkShellNoCC ({
            name = "${name}-tests";
            buildInputs = [ nativePkgs.${name}.components.tests.tests ] ++ cfg.tools;
          } // cfg.env);
      in
      rec {
        release =
          asZip
            { name = "hydra-${pkgs.stdenv.hostPlatform.system}"; }
            [ hydra-node hydra-tui ];

        hydra-node =
          embedRevision
            nativePkgs.hydra-node.components.exes.hydra-node
            "hydra-node"
            paddedRevision;

        hydra-chain-observer =
          embedRevision
            nativePkgs.hydra-chain-observer.components.exes.hydra-chain-observer
            "hydra-chain-observer"
            paddedRevision;

        hydra-cluster = pkgs.writers.writeBashBin "hydra-cluster" ''
          export PATH=$PATH:${hydra-node}/bin
          ${nativePkgs.hydra-cluster.components.exes.hydra-cluster}/bin/hydra-cluster "$@"
        '';

        inherit (nativePkgs.hydra-node.components.benchmarks) tx-cost;
        inherit (nativePkgs.hydra-node.components.exes) head-logic-diagrams;

        hydra-tui =
          embedRevision
            nativePkgs.hydra-tui.components.exes.hydra-tui
            "hydra-tui"
            paddedRevision;

        # The HeadLogic state viewer; exposed so it can be `nix run`.
        inherit (nativePkgs.head-state-viewer.components.exes) head-state-viewer;

        inherit (nativePkgs.hydraw.components.exes) hydraw;

        head-state-viewer-tests = mkTestShell "head-state-viewer";
        hydra-agda-tests = mkTestShell "hydra-agda";
        hydra-cardano-api-tests = mkTestShell "hydra-cardano-api";
        hydra-plutus-tests = mkTestShell "hydra-plutus";
        hydra-plutus-extras-tests = mkTestShell "hydra-plutus-extras";
        hydra-tx-tests = mkTestShell "hydra-tx";
        hydra-chain-observer-tests = mkTestShell "hydra-chain-observer";
        hydra-node-tests = mkTestShell "hydra-node";

        hydra-cluster-tests = pkgs.mkShellNoCC {
          name = "hydra-cluster-tests";
          HYDRA_DIJKSTRA_DEVNET = pkgs.dijkstra-devnet;
          buildInputs =
            [
              nativePkgs.hydra-cluster.components.tests.tests
              hydra-node
              hydra-chain-observer
              pkgs.cardano-node
              pkgs.cardano-cli
              pkgs.mithril-client-cli
              pkgs.check-jsonschema
              pkgs.etcd # hydra-cluster's HydraNode.hs runs hydra-node with SystemEtcd
            ] ++ lib.optionals pkgs.stdenv.isLinux [ pkgs.procps ];
        };
        hydra-tui-tests = pkgs.mkShellNoCC {
          name = "hydra-tui-tests";
          buildInputs =
            [
              nativePkgs.hydra-tui.components.tests.tests
              hydra-node
              pkgs.cardano-node
              pkgs.cardano-cli
              pkgs.etcd # hydra-cluster's HydraNode.hs runs hydra-node with SystemEtcd
            ];
        };

        hydra-node-bench = pkgs.mkShellNoCC {
          name = "hydra-node-bench";
          buildInputs = [
            nativePkgs.hydra-node.components.benchmarks.tx-cost
            nativePkgs.hydra-node.components.benchmarks.micro
            nativePkgs.hydra-node.components.benchmarks.snapshot
          ];
        };
        hydra-cluster-bench = pkgs.mkShellNoCC {
          name = "hydra-cluster-bench";
          buildInputs =
            [
              nativePkgs.hydra-cluster.components.benchmarks.bench-e2e
              hydra-node
              pkgs.cardano-node
              pkgs.cardano-cli
              pkgs.etcd # hydra-cluster's HydraNode.hs runs hydra-node with SystemEtcd
            ] ++ lib.optionals pkgs.stdenv.isLinux [ pkgs.procps ];
        };

        # Cost-centre profiled hydra-node (-fprof-late, profiled libraries).
        # No revision embedding: only meant for local profiling runs.
        hydra-node-prof = hsPkgsProfiled.hydra-node.components.exes.hydra-node;

        # Like hydra-cluster-bench, but the profiled hydra-node comes first on
        # PATH so bench runs spawn it; see hydra-cluster/bench/BASELINES.md for
        # how bench runs are driven.
        hydra-cluster-bench-prof = pkgs.mkShellNoCC {
          name = "hydra-cluster-bench-prof";
          buildInputs =
            [
              hydra-node-prof
              nativePkgs.hydra-cluster.components.benchmarks.bench-e2e
              pkgs.cardano-node
              pkgs.cardano-cli
              pkgs.etcd # hydra-cluster's HydraNode.hs runs hydra-node with SystemEtcd
            ] ++ lib.optionals pkgs.stdenv.isLinux [ pkgs.procps ];
        };
      } // staticPackages;
  };
}
