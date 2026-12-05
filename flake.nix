{
  description = "aihc-parser development flake";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  # Fixed corpus for the `bench-aihc-base` benchmark.  Pinned by commit here
  # and by narHash in flake.lock, so the benchmark measures the same 263 files
  # on every machine and every day.  Bump it deliberately, never casually: a
  # corpus change makes new numbers incomparable with old ones.
  inputs.aihc = {
    url = "github:ai-haskell-compiler/aihc/d2945515818982c5512e8d2e209a8b3b0d7b05bb";
    flake = false;
  };

  outputs = {
    nixpkgs,
    aihc,
    ...
  }: let
    systems = [
      "x86_64-linux"
      "aarch64-linux"
      "x86_64-darwin"
      "aarch64-darwin"
    ];
    forAllSystems = nixpkgs.lib.genAttrs systems;
    # The precompiled aihc executable of a GitHub release. The benchmark
    # report uses it to compile aihc-parser with AIHC. The release has
    # executables for two systems only. For each other system, the value is
    # null, and the report has no AIHC-compiled row. The hashes come from the
    # SHA256SUMS file of the release.
    aihcRelease = pkgs: let
      version = "0.3.3";
      assets = {
        aarch64-darwin = {
          target = "apple-arm64";
          hash = "sha256-42uwwJgBDBNqh07tV3mOOKLJfhOGLNiOghtzYrjgKNw=";
        };
        x86_64-linux = {
          target = "linux-amd64";
          hash = "sha256-hc8/+/YUQn+a9r4QGO1PZVmZF6yb30YLkodiOuHZD7w=";
        };
      };
      asset = assets.${pkgs.stdenv.hostPlatform.system} or null;
    in
      if asset == null
      then null
      else
        pkgs.stdenvNoCC.mkDerivation {
          pname = "aihc-release";
          inherit version;
          src = pkgs.fetchurl {
            url = "https://github.com/ai-haskell-compiler/aihc/releases/download/v${version}/aihc-${version}-${asset.target}.tar.gz";
            inherit (asset) hash;
          };
          dontConfigure = true;
          dontBuild = true;
          dontFixup = true;
          installPhase = ''
            install -Dm755 aihc "$out/bin/aihc"
          '';
        };
    projectSource = pkgs:
      pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [
          ./LICENSE
          ./CHANGELOG.md
          ./aihc-parser.cabal
          ./src
          ./test
          ./common
          ./docs
          ./app
          ./aihc-parser-compat
          ./tooling
          ./scripts
        ];
      };
    mkHsPkgs = pkgs: let
      hsLib = pkgs.haskell.lib;
      src = projectSource pkgs;
      localPackageNames = [
        "aihc-hackage"
        "aihc-parser"
        "aihc-parser-bench"
        "aihc-parser-bench-aihc"
        "aihc-parser-compat"
        "aihc-parser-tooling-common"
      ];
      isOverridableHaskellDrv = drv:
        pkgs.lib.isDerivation drv && drv.isHaskellLibrary or false;
      withoutProfiling = drv:
        hsLib.disableExecutableProfiling (hsLib.disableLibraryProfiling drv);
      parserTestFlags = [
        "--hide-successes"
        "--quickcheck-tests"
        "1000"
        "--quickcheck-timeout"
        "20s"
        "--quickcheck-shrinks"
        "10000"
      ];
      # Local packages are always built with tests and -Werror so that the
      # `checks` outputs reuse the exact same derivations as `packages`,
      # instead of forcing a second full compile of every local package.
      withStrictChecks = testFlags: drv:
        hsLib.overrideCabal drv (old: {
          doCheck = true;
          configureFlags = (old.configureFlags or []) ++ ["--ghc-options=-Werror"];
          inherit testFlags;
        });
      disableUpstreamChecks = builtins.mapAttrs (
        name: drv:
          if builtins.elem name localPackageNames || !(isOverridableHaskellDrv drv)
          then drv
          else
            hsLib.dontCheck
            (hsLib.dontHaddock
              (withoutProfiling drv))
      );
    in
      pkgs.haskell.packages.ghc9124.override {
        overrides = final: prev: let
          mkSubpackage = name: subpath: options:
            hsLib.overrideCabal
            (final.callCabal2nixWithOptions name (src + "/${subpath}") options {})
            (_old: {
              inherit src;
              postUnpack = ''
                sourceRoot+="/${subpath}"
                echo "source root reset to $sourceRoot"
              '';
            });
        in
          disableUpstreamChecks prev
          // {
            ghc-lib-parser = hsLib.dontCheck (hsLib.dontHaddock (
              withoutProfiling final.ghc-lib-parser_9_14_1_20251220
            ));
            aihc-cpp = hsLib.dontCheck (hsLib.dontHaddock (
              withoutProfiling (final.callHackageDirect {
                pkg = "aihc-cpp";
                ver = "1.0.0.2";
                sha256 = "1bsq5549wq9nz62qrij6iabac4xv57dbwcqnflgvbfimj910jcz6";
              } {})
            ));
            aihc-hackage =
              withStrictChecks [] (withoutProfiling (final.callCabal2nix
                  "aihc-hackage" (src + "/tooling/aihc-hackage") {}));
            aihc-parser = withStrictChecks parserTestFlags (withoutProfiling (final.callCabal2nix
              "aihc-parser"
              src {}));
            aihc-parser-bench =
              hsLib.doCheck (withoutProfiling (mkSubpackage
                  "aihc-parser-bench" "tooling/aihc-parser-bench" ""));
            aihc-parser-bench-aihc =
              withoutProfiling (mkSubpackage
                "aihc-parser-bench-aihc" "tooling/aihc-parser-bench-aihc" "");
            aihc-parser-compat =
              withoutProfiling (mkSubpackage
                "aihc-parser-compat" "aihc-parser-compat" "");
            aihc-parser-tooling-common =
              withoutProfiling (mkSubpackage
                "aihc-parser-tooling-common" "tooling/aihc-parser-tooling-common" "");
          };
      };
  in {
    packages = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
    in {
      default = hsPkgs.aihc-parser;
      aihc-parser = hsPkgs.aihc-parser;
      aihc-parser-bench = hsPkgs.aihc-parser-bench;
      parser-progress = hsPkgs.aihc-parser-tooling-common;
    });

    apps = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
      benchExe = pkgs.lib.getExe' hsPkgs.aihc-parser-bench "aihc-parser-bench";
      aihc = aihcRelease pkgs;
      # Compile aihc-parser-bench-aihc with AIHC and give it to the report.
      # AIHC gets the dependencies from Hackage, thus this step runs when the
      # app runs, not in the Nix sandbox. AIHC writes aihc.lock into the
      # package directory, thus the step uses a writable copy of the source.
      aihcCompiledReportArgs =
        if aihc == null
        then ''
          echo "No AIHC release for this system. The report has no AIHC-compiled row." >&2
          aihc_args=()
        ''
        else ''
          aihc_work=$(mktemp -d)
          trap 'rm -rf "$aihc_work"' EXIT
          mkdir -p "$aihc_work/workspace"
          cp -R ${projectSource pkgs} "$aihc_work/workspace/aihc-parser"
          chmod -R u+w "$aihc_work/workspace"
          echo "Compiling aihc-parser-bench-aihc with AIHC ${aihc.version}..." >&2
          TERM=dumb ${pkgs.lib.getExe' aihc "aihc"} build \
            "$aihc_work/workspace/aihc-parser/tooling/aihc-parser-bench-aihc" \
            --ignore-project \
            --workspace "$aihc_work/workspace" \
            --build-root "$aihc_work/build" \
            -O2 \
            --output "$aihc_work/bin" >&2
          aihc_args=(--aihc-compiled-exe "$aihc_work/bin/aihc-parser-bench-aihc" --aihc-version ${aihc.version})
        '';
      toolingExe = name: pkgs.lib.getExe' hsPkgs.aihc-parser-tooling-common name;
      mkProgressApp = name: description: {
        type = "app";
        program = toolingExe name;
        meta.description = description;
      };
    in {
      parser-progress = mkProgressApp "parser-progress" "Report parser test progress";
      lexer-progress = mkProgressApp "lexer-progress" "Report lexer test progress";
      parser-extension-progress = mkProgressApp "parser-extension-progress" "Report per-extension parser test progress";

      stackage-coverage = {
        type = "app";
        program = "${pkgs.writeShellApplication {
          name = "stackage-coverage";
          text = ''
            set -euo pipefail
            exec ${benchExe} coverage "$@"
          '';
        }}/bin/stackage-coverage";
        meta.description = "Report how many Stackage packages aihc-parser parses";
      };

      generate-reports = {
        type = "app";
        program = "${pkgs.writeShellApplication {
          name = "generate-reports";
          runtimeInputs = [pkgs.bash pkgs.gawk pkgs.gnugrep pkgs.coreutils];
          text = ''
            set -euo pipefail
            test -f aihc-parser.cabal || {
              echo "Run this app from the repository root." >&2
              exit 1
            }
            PARSER_PROGRESS_CMD=${toolingExe "parser-progress"} \
            LEXER_PROGRESS_CMD=${toolingExe "lexer-progress"} \
            PARSER_EXTENSION_PROGRESS_CMD="${toolingExe "parser-extension-progress"} --markdown" \
            PARSER_EXTENSION_PROGRESS_TEXT_CMD=${toolingExe "parser-extension-progress"} \
            STACKAGE_COVERAGE_CMD="${benchExe} coverage" \
              exec ./scripts/update-generated-content.sh "''${1:---update}"
          '';
        }}/bin/generate-reports";
        meta.description = "Regenerate the README status table and the extension support docs";
      };

      bench-aihc-base = {
        type = "app";
        program = "${pkgs.writeShellApplication {
          name = "bench-aihc-base";
          text = ''
            set -euo pipefail
            exec ${benchExe} aihc-base --source ${aihc}/core-libs/aihc-base "$@"
          '';
        }}/bin/bench-aihc-base";
        meta.description = "Parse aihc-base at a pinned commit and force every module with deepseq";
      };

      generate-benchmarks = {
        type = "app";
        program = "${pkgs.writeShellApplication {
          name = "generate-benchmarks";
          runtimeInputs = [
            pkgs.bash
            pkgs.git
          ];
          text = ''
            set -euo pipefail
            test -f aihc-parser.cabal || {
              echo "Run this app from the repository root." >&2
              exit 1
            }
            ${aihcCompiledReportArgs}
            ${benchExe} report "''${aihc_args[@]}" "$@"
          '';
        }}/bin/generate-benchmarks";
        meta.description = "Regenerate BENCHMARKS.md from a Stackage snapshot";
      };
    });

    checks = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
      src = projectSource pkgs;
      ghcEnv = hsPkgs.ghcWithPackages (p: [p.aihc-parser p.doctest]);
      parserProgress = pkgs.lib.getExe' hsPkgs.aihc-parser-tooling-common "parser-progress";
      lexerProgress = pkgs.lib.getExe' hsPkgs.aihc-parser-tooling-common "lexer-progress";
      extensionProgress = pkgs.lib.getExe' hsPkgs.aihc-parser-tooling-common "parser-extension-progress";
      sourceCheck = name: inputs: command:
        pkgs.runCommand name {
          nativeBuildInputs = inputs;
          inherit src;
        } ''
          cp -r "$src" source
          chmod -R u+w source
          cd source
          ${command}
          touch "$out"
        '';
    in {
      parser-tests = hsPkgs.aihc-parser;
      parser-compat-tests = hsPkgs.aihc-parser-compat;
      hackage-tests = hsPkgs.aihc-hackage;
      parser-bench-tests = hsPkgs.aihc-parser-bench;
      doctest = sourceCheck "aihc-parser-doctest" [ghcEnv] ''
        packageDb=$(ghc --print-global-package-db)
        doctest -XGHC2021 -package-db="$packageDb" -isrc \
          src/Aihc/Parser/Parens.hs \
          src/Aihc/Parser/Pretty.hs \
          src/Aihc/Parser/Shorthand.hs \
          src/Aihc/Parser.hs
      '';
      parser-progress-strict = sourceCheck "aihc-parser-progress-strict" [] ''
        ${parserProgress} --strict
      '';
      lexer-progress-strict = sourceCheck "aihc-lexer-progress-strict" [] ''
        ${lexerProgress} --strict
      '';
      extension-progress-strict = sourceCheck "aihc-parser-extension-progress-strict" [] ''
        ${extensionProgress} --strict
      '';
      haskell-format = sourceCheck "aihc-parser-haskell-format" [pkgs.ormolu pkgs.findutils] ''
        find src test common app tooling -name '*.hs' -not -path '*/Test/Fixtures/*' -print0 | xargs -0 -r ormolu --mode check
      '';
      haskell-lint = sourceCheck "aihc-parser-haskell-lint" [pkgs.hlint pkgs.findutils] ''
        find src test common app tooling -name '*.hs' -not -path '*/Test/Fixtures/*' -print0 | xargs -0 -r hlint
      '';
      cabal-format = sourceCheck "aihc-parser-cabal-format" [pkgs.haskellPackages.cabal-gild pkgs.findutils] ''
        failed=0
        while IFS= read -r -d "" file; do
          cabal-gild --mode check --input "$file" || failed=1
        done < <(find . -name '*.cabal' -print0)
        test "$failed" -eq 0
      '';
    });

    devShells = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
    in {
      default = pkgs.mkShell {
        packages = [
          hsPkgs.ghc
          pkgs.cabal-install
          pkgs.just
          pkgs.ormolu
          pkgs.hlint
          pkgs.haskellPackages.cabal-gild
          pkgs.pkg-config
          pkgs.zlib
        ];
      };
    });

    formatter = forAllSystems (system: (import nixpkgs {inherit system;}).alejandra);
  };
}
