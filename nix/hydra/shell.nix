# A shell setup providing build tools and utilities for a development
# environment. The main shell environment is based on haskell.nix and uses the
# same nixpkgs as the default nix builds (see default.nix).

{ self, ... }: {

  perSystem = { pkgs, hsPkgs, compiler, self', inputs', ... }:
    let
      # Clean nixpkgs (no haskell.nix / nix-npm-buildpackage overlays). The
      # overlaid `pkgs` routes node packages through nix-npm-buildpackage,
      # which fails to build playwright-test, so take it from upstream instead.
      cleanPkgs = inputs'.nixpkgs.legacyPackages;

      buildInputs = [
        # NB the spec toolchain (agda + typst + PyMuPDF) is NOT here: it lives
        # in its own `nix develop .#spec` shell, defined next to the spec build
        # in nix/hydra/spec.nix and used by `just spec`.
        # To compile hydra scripts
        pkgs.aiken
        pkgs.cabal-fmt
        pkgs.cabal-install
        # Handy tool to debug the cabal build plan
        pkgs.cabal-plan
        # To interact with cardano-node and integration tests
        pkgs.cardano-cli
        # For integration tests
        pkgs.cardano-node
        # For validating JSON instances against a pre-defined schema
        pkgs.check-jsonschema
        pkgs.fourmolu
        pkgs.git
        # For plotting results of hydra-cluster benchmarks
        pkgs.gnuplot
        pkgs.haskell-language-server
        # The interactive Glasgow Haskell Compiler as a Daemon
        pkgs.haskellPackages.ghcid
        # Generate a graph of the module dependencies in the "dot" format
        pkgs.haskellPackages.graphmod
        # To interact with mithril and integration tests
        pkgs.jq
        pkgs.mithril-client-cli
        pkgs.nixpkgs-fmt
        pkgs.nodejs
        pkgs.pkg-config
        # For generating plantuml drawings
        pkgs.plantuml
        # Handy to interact with the hydra-node via websockets
        pkgs.websocat
        pkgs.weeder
        pkgs.yarn
        pkgs.yq
        pkgs.nix-fast-build
        pkgs.just
        # Rust development tools
        pkgs.rustc
        pkgs.cargo
        pkgs.rustfmt
        pkgs.clippy
        pkgs.rust-analyzer
      ];

      libs = [
        # Upstream dependencies
        pkgs.glibcLocales
        pkgs.libsodium-vrf # from iohk-nix overlay
        pkgs.secp256k1
        pkgs.libblst # from iohk-nix overlay
        pkgs.lmdb
        pkgs.xz
        pkgs.zlib
        pkgs.snappy # for grapesy
        pkgs.protobuf # for grapesy
        # Hydra dependencies
        pkgs.etcd # Build-time dependency (static binary to be embedded)
        pkgs.librust_accumulator # From cardano-scaling/rust-accumulator
      ]
      ++
      pkgs.lib.optionals pkgs.stdenv.isLinux [
        pkgs.liburing
        pkgs.systemd
        pkgs.selfci
        pkgs.procps
      ];

      haskellNixShell = (hsPkgs.shellFor {
        withHoogle = true;
        buildInputs = libs ++ buildInputs;
        # Always create missing golden files
        shellHook = ''
          if ! which cardano-node > /dev/null 2>&1; then
            echo "WARNING: 'cardano-node' not found"
          fi
          if ! which cardano-cli > /dev/null 2>&1; then
            echo "WARNING: 'cardano-cli' not found"
          fi
        '';
      }).overrideAttrs {

        CREATE_MISSING_GOLDEN = 1;

        # Force a UTF-8 locale because many Haskell programs and tests
        # assume this.
        LANG = "en_US.UTF-8";

        GIT_SSL_CAINFO = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";

      };
      # A "cabal-only" shell which does not use haskell.nix
      cabalShell = pkgs.mkShell {
        name = "hydra-node-cabal-shell";

        buildInputs = libs ++ [
          pkgs.buildPackages.haskell-nix.compiler.${compiler}
          pkgs.cabal-install
          pkgs.pkg-config
        ] ++ buildInputs;

        # Ensure native libraries are available to TH splices on Linux and macOS.
        LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath libs;
        DYLD_LIBRARY_PATH = pkgs.lib.makeLibraryPath libs;

        # Force a UTF-8 locale because many Haskell programs and tests
        # assume this.
        LANG = "en_US.UTF-8";

        # Make the shell suitable for the stack nix integration
        # <nixpkgs/pkgs/development/haskell-modules/generic-stack-builder.nix>
        GIT_SSL_CAINFO = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
        STACK_IN_NIX_SHELL = "true";
      };

      # A shell which does provide hydra-node and hydra-cluster executables along
      # with cardano-node, cardano-cli and mithril-client.
      exeShell = pkgs.mkShell {
        name = "hydra-node-exe-shell";

        buildInputs = [
          self'.packages.hydra-node
          self'.packages.hydra-cluster
          pkgs.cardano-node
          pkgs.cardano-cli
          pkgs.etcd
          pkgs.mithril-client-cli
        ];
      };

      # A shell setup providing build tools and utilities for the demo
      demoShell = pkgs.mkShell {
        name = "hydra-demo-shell";
        buildInputs = [
          self'.packages.hydra-node
          self'.packages.hydra-tui
          run-tmux
          pkgs.cardano-node
          pkgs.cardano-cli
          pkgs.pumba
        ];
      };

      # Shell for driving the head-state-viewer web UI with
      # Playwright: screenshots and click-through of the jsaddle-warp app,
      # whose DOM is built over a websocket and so cannot be captured by a
      # one-shot headless screenshot. Browsers come from the NixOS-patched
      # playwright-driver so nothing is downloaded at runtime.
      headStateUIShell = pkgs.mkShell {
        name = "hydra-head-state-ui-shell";
        buildInputs = [
          pkgs.nodejs
          cleanPkgs.playwright-test
        ];
        # Make `@playwright/test` and `playwright` importable from scripts.
        NODE_PATH = "${cleanPkgs.playwright-test}/lib/node_modules";
        PLAYWRIGHT_BROWSERS_PATH = "${cleanPkgs.playwright-driver.browsers}";
        PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS = "true";
        PLAYWRIGHT_SKIP_BROWSER_DOWNLOAD = "1";
      };

      # If you want to modify `Python` code add `libtmux` and pyyaml to the
      # `buildInputs` then enter it and then run `Python` module directly so you
      # have fast devel cycle.
      run-tmux = pkgs.writers.writePython3Bin
        "run-tmux"
        { libraries = with pkgs.python3Packages; [ libtmux pyyaml ]; }
        (builtins.readFile "${self}/demo/run-tmux.py");

      run-delegated-demo = pkgs.writers.writePython3Bin
        "run-delegated-demo"
        { libraries = with pkgs.python3Packages; [ libtmux pyyaml ]; }
        (builtins.readFile "${self}/delegated-demo/run-tmux.py");

      # Shell for the "operators as mediators" demo. Unlike demoShell it also
      # brings websocat/jq/curl, which the bash/websocat actor drivers need, and
      # tmux for run-delegated-demo.
      delegatedDemoShell = pkgs.mkShell {
        name = "hydra-delegated-demo-shell";
        buildInputs = [
          self'.packages.hydra-node
          run-delegated-demo
          pkgs.cardano-node
          pkgs.cardano-cli
          pkgs.websocat
          pkgs.jq
          pkgs.curl
          pkgs.gawk
          pkgs.nodejs
          pkgs.tmux
        ];
      };
    in
    {
      devShells = {
        default = haskellNixShell;
        cabalOnly = cabalShell;
        exes = exeShell;
        demo = demoShell;
        delegated-demo = delegatedDemoShell;
        headStateUI = headStateUIShell;
      } // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
        dashboard-recording = cleanPkgs.mkShellNoCC {
          packages = [
            (cleanPkgs.python3.withPackages (p: [ p.playwright ]))
            cleanPkgs.ffmpeg
            cleanPkgs.prometheus
            cleanPkgs.grafana
          ];
          PLAYWRIGHT_BROWSERS_PATH = "${cleanPkgs.playwright-driver.browsers}";
          GRAFANA_HOME = "${cleanPkgs.grafana}/share/grafana";
          FONTCONFIG_FILE = cleanPkgs.makeFontsConf { fontDirectories = [ cleanPkgs.dejavu_fonts ]; };
        };
        head-lifecycle-demo = cleanPkgs.mkShellNoCC {
          inputsFrom = [ self'.packages.hydra-cluster-bench self'.devShells.dashboard-recording ];
          inherit (self'.devShells.dashboard-recording) PLAYWRIGHT_BROWSERS_PATH GRAFANA_HOME FONTCONFIG_FILE;
        };
      };
    };
}
