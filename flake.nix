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

  # The Nix scripts of the aihc repository that compile aihc-parser with
  # AIHC in the Nix sandbox: aihc-release.nix gives the precompiled aihc
  # of a release, and aihc-lock.nix builds the packages of an aihc.lock
  # file. This input is separate from `aihc`, so that a change to the
  # scripts does not change the `bench-aihc-base` corpus.
  inputs.aihc-nix = {
    url = "github:ai-haskell-compiler/aihc/0e7430f9a673b302abf698c4028b76f7df8b6dab";
    flake = false;
  };

  outputs = {
    nixpkgs,
    aihc,
    aihc-nix,
    ...
  }: let
    systems = [
      "x86_64-linux"
      "aarch64-linux"
      "x86_64-darwin"
      "aarch64-darwin"
    ];
    forAllSystems = nixpkgs.lib.genAttrs systems;
    # The precompiled aihc of the latest release. The script of the aihc
    # repository can have an older release, so the version and the hashes
    # are here. The hashes come from the SHA256SUMS file of the release. The
    # value is null for a system that has no release.
    aihcRelease = pkgs: let
      version = "1.0.2";
      assets = {
        aarch64-darwin = {
          target = "apple-arm64";
          sha256 = "510e276b267dd007dac615e4fcb7c8144fd562c268ce73c0a408dbae605967f3";
        };
        x86_64-linux = {
          target = "linux-amd64";
          sha256 = "1da5f04a98d4183ee9c6cc1dbd7f08cbb250b567d6e2b3920903b4ecc37b8d81";
        };
      };
      asset = assets.${pkgs.stdenv.hostPlatform.system} or null;
    in
      if asset == null
      then null
      else
        (import "${aihc-nix}/scripts/nix/aihc-release.nix" pkgs).overrideAttrs {
          inherit version;
          src = pkgs.fetchurl {
            url = "https://github.com/ai-haskell-compiler/aihc/releases/download/v${version}/aihc-${version}-${asset.target}.gz";
            inherit (asset) sha256;
          };
        };
    # aihc-parser-bench-aihc, compiled by the precompiled aihc of a
    # release. The release has executables for two systems only. For each
    # other system, the value is null, and the benchmark report has no
    # AIHC-compiled row.
    #
    # The core and Hackage packages come from aihc.lock, which gives the
    # hash of each archive. Thus the build runs in the Nix sandbox. After a
    # change to the dependencies, write the lock again with an aihc that
    # adds the hashes, for each platform:
    #
    #   aihc plan aihc-parser-bench-aihc --update
    #   aihc plan aihc-parser-bench-aihc --update --target linux-amd64
    aihcCompiledBench = pkgs: let
      release = aihcRelease pkgs;
      lockPackages = import "${aihc-nix}/scripts/nix/aihc-lock.nix" {
        inherit pkgs;
        aihc = release;
        buildFlags = ["-O2"];
      };
    in
      if release == null
      then null
      else
        (lockPackages.buildPackage {
          name = "aihc-parser-bench-aihc";
          # aihc finds the local packages of the lock in cabal.project.
          src = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions [
              (pkgs.lib.fileset.fromSource (projectSource pkgs))
              ./cabal.project
            ];
          };
          input = "aihc-parser-bench-aihc";
          lockFile = ./tooling/aihc-parser-bench-aihc/aihc.lock;
          executables = ["aihc-parser-bench-aihc"];
        })
        // {
          aihcVersion = release.version;
        };
    # The precompiled aihc of a release, with the tools that its builds
    # need. aihc compiles C with clang and archives with the LLVM tools.
    # Some Hackage packages have Happy, Alex, or hsc2hs sources. The tools
    # are on the PATH of aihc only, so they do not replace the C compiler
    # of the development shell. The value is null for a system that has no
    # release.
    aihcWithTools = pkgs: let
      release = aihcRelease pkgs;
      tools = [
        pkgs.llvmPackages.bintools
        pkgs.llvmPackages.clang
        pkgs.haskellPackages.happy
        pkgs.haskellPackages.alex
      ];
    in
      if release == null
      then null
      else
        pkgs.symlinkJoin {
          name = "aihc-with-tools-${release.version}";
          paths = [release];
          nativeBuildInputs = [pkgs.makeWrapper];
          postBuild = ''
            wrapProgram "$out/bin/aihc" \
              --prefix PATH : ${pkgs.lib.makeBinPath tools} \
              --set-default AIHC_HSC2HS ${pkgs.haskellPackages.hsc2hs}/bin/hsc2hs
          '';
          meta.mainProgram = "aihc";
        };
    projectSource = pkgs:
      pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [
          ./LICENSE
          ./CHANGELOG.md
          ./aihc-parser.cabal
          ./src
          ./src-flat
          ./src-instances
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
      # The benchmark report compares ghc-lib-parser with aihc-parser. Both
      # use -O2, the same as in cabal.project, so that each parser is as fast
      # as GHC can make it.
      withO2 = drv: hsLib.appendConfigureFlag drv "--enable-optimization=2";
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
            ghc-lib-parser = withO2 (hsLib.dontCheck (hsLib.dontHaddock (
              withoutProfiling final.ghc-lib-parser_9_14_1_20251220
            )));
            aihc-cpp = hsLib.dontCheck (hsLib.dontHaddock (
              withoutProfiling (final.callHackageDirect {
                pkg = "aihc-cpp";
                ver = "2.0.0.2";
                sha256 = "sha256-Wn3Gxxf9JvzLlLWKEtuztz6N4sH4E3R6MKepM/pgyXw=";
              } {})
            ));
            aihc-hackage =
              withStrictChecks [] (withoutProfiling (final.callCabal2nix
                  "aihc-hackage" (src + "/tooling/aihc-hackage") {}));
            aihc-parser = withO2 (withStrictChecks parserTestFlags (withoutProfiling (final.callCabal2nix
              "aihc-parser"
              src {})));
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
              hsLib.doCheck (withoutProfiling (mkSubpackage
                "aihc-parser-tooling-common" "tooling/aihc-parser-tooling-common" ""));
          };
      };
  in {
    packages = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
    in
      {
        default = hsPkgs.aihc-parser;
        aihc-parser = hsPkgs.aihc-parser;
        aihc-parser-bench = hsPkgs.aihc-parser-bench;
        parser-progress = hsPkgs.aihc-parser-tooling-common;
      }
      // pkgs.lib.optionalAttrs (aihcCompiledBench pkgs != null) {
        aihc-parser-bench-aihc = aihcCompiledBench pkgs;
      });

    apps = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      hsPkgs = mkHsPkgs pkgs;
      benchExe = pkgs.lib.getExe' hsPkgs.aihc-parser-bench "aihc-parser-bench";
      aihcBench = aihcCompiledBench pkgs;
      aihcCompiledReportArgs =
        if aihcBench == null
        then ''
          echo "No AIHC release for this system. The report has no AIHC-compiled row." >&2
          aihc_args=()
        ''
        else ''
          aihc_args=(--aihc-compiled-exe ${pkgs.lib.getExe' aihcBench "aihc-parser-bench-aihc"} --aihc-version ${aihcBench.aihcVersion})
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
    in
      {
        parser-tests = hsPkgs.aihc-parser;
        parser-compat-tests = hsPkgs.aihc-parser-compat;
        hackage-tests = hsPkgs.aihc-hackage;
        parser-tooling-tests = hsPkgs.aihc-parser-tooling-common;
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
      }
      // pkgs.lib.optionalAttrs (aihcCompiledBench pkgs != null) {
        # A change to the parser must still compile with AIHC.
        aihc-parser-bench-aihc = aihcCompiledBench pkgs;
      });

    devShells = forAllSystems (system: let
      pkgs = import nixpkgs {inherit system;};
      aihcTool = aihcWithTools pkgs;
      ciHsPkgs = pkgs.haskell.packages.ghc912;
    in {
      # The compiler is GHC 9.12 from the `ghc912` package set of nixpkgs,
      # and not the GHC of `mkHsPkgs`. The binary cache of nixpkgs has this
      # package set and each tool here, so Nix builds nothing from source
      # for this shell. The default GHC of nixpkgs is too old: the tests
      # use MultilineStrings, which needs GHC 9.12. CI uses this shell and
      # builds the Haskell packages with cabal.
      default = pkgs.mkShell {
        packages =
          [
            ciHsPkgs.ghc
            pkgs.cabal-install
            pkgs.just
            pkgs.ormolu
            pkgs.hlint
            pkgs.haskellPackages.cabal-gild
            ciHsPkgs.doctest
            pkgs.pkg-config
            pkgs.zlib
          ]
          ++ pkgs.lib.optional (aihcTool != null) aihcTool;
      };
    });

    formatter = forAllSystems (system: (import nixpkgs {inherit system;}).alejandra);
  };
}
