{...}:

let
  sources = import ./sources.nix;

  pkgs = origPkgs // myPkgs;
  origPkgs = import sources.nixpkgs {
    overlays = [
      # only apply overlay for emacs packages; not for emacs itself.
      # to get newer emacs package versions
      (import "${sources.emacs-overlay}/overlays/package.nix")
    ];
    config.doCheckByDefault = false;
    config.allowUnfree = true;
  };
  lib = origPkgs.lib;

  # To update WebBridge: choose a release from latest/version.json, set this
  # version, copy the two binary hashes from that manifest, and recompute the
  # skill fetchzip hash below with `nix-prefetch-url --unpack <skill-url>`.
  kimiWebbridgeVersion = "v2.0.41";

  myPkgs = {

    emacs = (let
      repoMeta = sources.emacs-git;
    in
      (origPkgs.emacs-nox.override {
        srcRepo = true;
        withSelinux = false;
        withSystemd = false;
        withCompressInstall = false;
        withNativeCompilation = true;
      }).overrideAttrs (old: {
        name = "emacs-nox-${repoMeta.branch}-${repoMeta.rev}";
        version = repoMeta.rev;
        src = repoMeta;
        # These release backports are already included in the pinned master.
        # Keep the Nix integration and native-compilation patches.
        patches = lib.filter (patch: !(lib.elem (patch.name or "") [
          "CVE-2026-108976.patch"
          "CVE-2024-53920.patch"
          "fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch"
          "fix-regression-after--fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch"
        ])) old.patches;
        dontStrip = true;
        CFLAGS = (old.CFLAGS or "") + " -g3";
        CXXFLAGS = (old.CXXFLAGS or "") + " -g3";
        postPatch = old.postPatch + ''
          substituteInPlace lisp/loadup.el \
            --replace-warn '(emacs-repository-get-version)' '"${repoMeta.rev}"' \
            --replace-warn '(emacs-repository-get-branch)' '"${repoMeta.branch}"'
        '';
      })
    );

    jujutsu = origPkgs.jujutsu.overrideAttrs (finalAttrs: old: {
      patches = (old.patches or []) ++ [
        (pkgs.fetchpatch {
          # LFS snapshot filter support, ported to jujutsu 0.48.0.
          url = "https://github.com/blahgeek/jujutsu/commit/3931ada3b09b2a05bf979dc8044ca4380f0f6232.patch";
          hash = "sha256-VQt+btSUCwFGQ+AkGWoObg3Ii28Zr3DMSnojogWqxKs=";
        })
      ];
      cargoDeps = pkgs.rustPlatform.fetchCargoVendor {
        inherit (old) pname version src;
        inherit (finalAttrs) patches;
        hash = "sha256-KQ8IGI4gjYmY/YmvsS6VZrrJdnG9sHMa0zxUoXh4X30=";
      };
    });

    kimi-webbridge = let
      release =
        if !pkgs.stdenv.hostPlatform.isLinux then
          throw "kimi-webbridge is only packaged for Linux"
        else if pkgs.stdenv.hostPlatform.isAarch64 then {
          arch = "arm64";
          hash = "sha256-QOjDfnjlysdzqDJ32wV8zvpJwyq9YIieKl0ZqoaSsnU=";
        } else if pkgs.stdenv.hostPlatform.isx86_64 then {
          arch = "amd64";
          hash = "sha256-oXJPp+pYfap85AWJ23fM7rhfTbZmNoaqLXRLiQL8vfI=";
        } else
          throw "kimi-webbridge is only packaged for Linux aarch64 and x86_64";
    in pkgs.stdenvNoCC.mkDerivation {
      pname = "kimi-webbridge";
      version = lib.removePrefix "v" kimiWebbridgeVersion;
      src = pkgs.fetchurl {
        url = "https://cdn.kimi.com/webbridge/${kimiWebbridgeVersion}/releases/kimi-webbridge-linux-${release.arch}";
        inherit (release) hash;
      };
      dontUnpack = true;
      installPhase = ''
        install -Dm755 "$src" "$out/bin/kimi-webbridge"
      '';
    };

    kimi-webbridge-skill = let
      src = pkgs.fetchzip {
        url = "https://cdn.kimi.com/webbridge/${kimiWebbridgeVersion}/skills/kimi-webbridge.tar.gz";
        hash = "sha256-lxyNr5oSMh7B1OfnEftn4xxHQhTFH/tt7w6Vu8wE8qY=";
        stripRoot = true;
      };
    in pkgs.runCommand "kimi-webbridge-skill" {} ''
      mkdir $out
      cp -a ${src}/. $out/kimi-webbridge
      chmod -R u+w $out
      # The skill assumes the official installer layout; our binary is on PATH.
      substituteInPlace $out/kimi-webbridge/SKILL.md \
        --replace-fail '~/.kimi-webbridge/bin/kimi-webbridge' '${pkgs.kimi-webbridge}/bin/kimi-webbridge'
    '';

    emacs-lsp-booster = (pkgs.rustPlatform.buildRustPackage rec {
      pname = "emacs-lsp-booster";
      version = sources.emacs-lsp-booster.rev;
      src = sources.emacs-lsp-booster;
      cargoHash = "sha256-7lIceMT2hJplHU2VIN1O8IiGE6+DxO4/uM8pYS/qvlE=";
      doCheck = false;
    });

    # notmuch 0.40 has a few flaky test failures (emacs crypto tests) in the
    # sandboxed build env; skip its test suite.
    notmuch = origPkgs.notmuch.overrideAttrs (old: {
      doCheck = false;
    });
  };

  flake-compat = import sources.flake-compat;
  pyproject-nix = (import sources.pyproject-nix) { inherit lib; };
  uv2nix = (import sources.uv2nix) { inherit lib pyproject-nix; };

  # This custom mkWrapper combines symlinkJoin & writeShellApplication.
  # symlinkJoin is required for linking other shared files to ~/.nix-profile/
  # Do not use the usual symlinkJoin + postBuild wrapProgram because it's not easy to use
  mkWrapper = {
    name, pkg, envs ? {}, deps ? [], scriptPrepend ? "",
  } : (
    let wrapperScript = pkgs.writeShellApplication {
          name = "${name}-script-tmp";
          runtimeInputs = deps;
          runtimeEnv = envs;
          text = scriptPrepend + "\n" + ''
            # by custom mkWrapper in home.nix
            exec -a "$0" becbcb4e/bin/.${name}-impl "$@"
          '';
        };
    in
      pkgs.symlinkJoin {
        name = "${name}-wrapped";
        paths = [ pkg ];
        buildInputs = [ pkgs.gnused ];
        postBuild = ''
          [ -e $out/bin/.${name}-impl ] && exit 1
          mv $out/bin/${name} $out/bin/.${name}-impl
          cat ${wrapperScript}/bin/${name}-script-tmp | sed 's|becbcb4e|'$out'|' > $out/bin/${name}
          chmod +x $out/bin/${name}
        '';
      }
  );

  # make treesit grammars available under lib/ for emacs.
  # Emacs assumes the dynamic library for LANG is libtree-sitter-LANG.EXT
  mkTreesitGrammar = name :
    (let t = pkgs.tree-sitter-grammars."tree-sitter-${name}";
     in
       pkgs.runCommand "treesit-grammar-${name}" {} ''
        mkdir -p $out/lib/
        ln -s ${t}/parser $out/lib/libtree-sitter-${name}.so
      '');

  # copy entire folder, replace @@@ to each file's dir path
  mkConfigDir = dir: pkgs.runCommand "config-${builtins.baseNameOf dir}" {} ''
    cp -ar ${dir} $out
    chmod -R +w $out
    # NOTE: double quote before dollar below is used for escaping inside nix string literal
    find $out -type f -exec bash -c 'sed -i "s|@@@|''${1%/*}|g" "$1"' _ {} \;
  '';

  myScripts =
    builtins.mapAttrs
      (name: _: pkgs.writeShellApplication {
        name = name;
        runtimeInputs = [ pkgs.jq pkgs.curl ];  # set some common tools
        runtimeEnv = if lib.filesystem.pathIsDirectory ./etc/my-scripts/${name}.d then {
          _SCRIPT_DATA_DIR = "${./etc/my-scripts/${name}.d}";
        } else {};
        bashOptions = [];  # "errexit" "nounset" "pipefail"
        text = builtins.readFile ./etc/my-scripts/${name};
        checkPhase = "";
      })
      (lib.filterAttrs
        (name: type: type == "regular" && !(lib.hasSuffix ".py" name) && !(lib.hasSuffix ".lock" name))
        (builtins.readDir ./etc/my-scripts))
    //
    lib.mapAttrs'
      (name: _:
        if builtins.pathExists ./etc/my-scripts/${name}.lock then
          (let
            script = uv2nix.lib.scripts.loadScript { script = ./etc/my-scripts/${name}; };
            overlay = script.mkOverlay { sourcePreference = "wheel"; };
            pythonSet = (pkgs.callPackage pyproject-nix.build.packages {
              python = pkgs.python3;
            }).overrideScope overlay;
          in {
            name = name;  # keep ".py" in name
            value = pkgs.writeScriptBin name (
              script.renderScript {
                venv = script.mkVirtualEnv { inherit pythonSet; };
              }
            );
          })
        else ({
          name = name;  # keep ".py" in name
          value = pkgs.writers.writePython3Bin name {} (builtins.readFile ./etc/my-scripts/${name});
        })
      )
      (lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".py" name)
        (builtins.readDir ./etc/my-scripts))
  ;

  # a common shell launcher that sets common envvars and ~/.profile
  wrapWithProfileLauncher =
    let
      envs = {
        RIPGREP_CONFIG_PATH = ./etc/ripgrep/ripgrep.config;
        GIT_CONFIG_GLOBAL = "${mkConfigDir ./etc/git}/config";
        JJ_CONFIG = "${mkConfigDir ./etc/jj}/config.toml:~/.config/jj/config.toml";
      };
    in
      name: orig: mkWrapper {
        name = name;
        pkg = orig;
        # why not `envs`:
        # JJ_CONFIG "~/.config/jj/config.toml" needs custom quote that should be expanded in runtime
        scriptPrepend = (
          pkgs.lib.strings.concatMapAttrsStringSep "" (k: v: "export ${k}=\"${v}\"\n") envs +
          ''
            # shellcheck disable=SC1090
            [ -f ~/.profile ] && source ~/.profile
          ''
        );
      };

  in

pkgs.buildEnv {
  name = "blahgeek-profile";

  paths =
    (let
      # PI CODING AGENT
      skills = pkgs.symlinkJoin {
        name = "agent-skills";
        paths = [
          ./etc/agent-skills
          pkgs.kimi-webbridge-skill
          (pkgs.linkFarm "more-skills" [
            { name = "lark-suite"; path = "${sources.lark-suite-skills}/lark-suite"; }
            # I don't like agent-browser, it bundles many other skills
            # see playwright-cli below
            { name = "playwright-cli"; path = "${pkgs.playwright}/lib/tools/skills/playwright-cli"; }
          ])
        ];
      };
      deps = [
        # Single-user build (DROPBEAR_SVR_MULTIUSER=0) for running in an
        # unprivileged userns container where only one uid is mapped and
        # setgroups(2) is denied.
        (pkgs.dropbear.overrideAttrs (old: {
          patches = (old.patches or []) ++ [
            ./patches/dropbear-single-user-userns.patch
          ];
        }))
        pkgs.bash
        # prevent nesting
        pkgs.pi-coding-agent
      ];
      piExtensionsSource = builtins.path {
        path = ./etc/pi/extensions;
        name = "pi-agent-extensions-source";
        filter = path: type: baseNameOf path != "node_modules" && baseNameOf path != "result";
      };
      piExtensions = pkgs.buildNpmPackage {
        pname = "pi-agent-extensions";
        version = "0.0.0";
        src = piExtensionsSource;
        npmDepsHash = "sha256-O7du+fHUvTEtT9NPDb7nciF6/DN9yhdY9doU3t2z1mg=";
        dontNpmBuild = true;
        doCheck = true;
        npmInstallFlags = [ "--ignore-scripts" "--omit=peer" ];
        checkPhase = ''
          runHook preCheck
          mkdir -p node_modules/@earendil-works
          ln -s "${piPackageDir}" node_modules/@earendil-works/pi-coding-agent
          for package in pi-agent-core pi-ai pi-tui; do
            ln -s "${piPackageDir}/node_modules/@earendil-works/$package" \
              "node_modules/@earendil-works/$package"
          done
          ln -s "${piPackageDir}/node_modules/typebox" node_modules/typebox
          node_modules/.bin/tsc --noEmit
          runHook postCheck
        '';
        preInstall = "npm prune --ignore-scripts --omit=dev --omit=peer";
        installPhase = ''
          runHook preInstall
          mkdir -p $out
          cp package.json $out/
          cp -r src/. node_modules $out/
          runHook postInstall
        '';
      };
      piAgent = pkgs.linkFarm "pi-agent" [
        { name = "skills"; path = skills; }
        { name = "extensions"; path = piExtensions; }
        { name = "keybindings.json"; path = ./etc/pi/keybindings.json; }
        { name = "mcp.json"; path = ./etc/pi/mcp.json; }
        { name = "sandbox-http-proxy.yaml"; path = ./etc/pi/sandbox-http-proxy.yaml; }
      ];
      piRuntimeEnv = {
        PI_PACKAGE_DIR = piPackageDir;
        PI_CODING_AGENT_DIR = piAgent;
        PI_REQUIRED_APIKEYS = ''
              KIMI_API_KEY:code.kimi.com
              DEEPSEEK_API_KEY:api.deepseek.com
              EXA_API_KEY:api.exa.ai
              GH_TOKEN:api.github.com:blahgeek^agent-ro
            '';
        RUN_PI_EXTRA_ARGS = "--append-system-prompt ${./etc/pi/sp-append.md}";

        PI_OFFLINE = "true";
        PI_HARDWARE_CURSOR = "1";

        GIT_CONFIG_GLOBAL = "${mkConfigDir ./etc/git}/config-agent";
      };
      # to make system prompt (which include pi package dir) short. see run.sh
      piPackageDir = "${pkgs.pi-coding-agent}/lib/node_modules/pi-monorepo";
    in [
      (wrapWithProfileLauncher "pi" (pkgs.writeShellApplication {
        name = "pi";
        runtimeInputs = deps;
        runtimeEnv = piRuntimeEnv;
        text = builtins.readFile ./etc/pi/run.sh;
      }))
      (wrapWithProfileLauncher "pi-readonly" (pkgs.writeShellApplication {
        name = "pi-readonly";
        runtimeInputs = deps;
        runtimeEnv = piRuntimeEnv // {
          RUN_PI_EXTRA_ARGS = builtins.concatStringsSep " " [
            # allow mcp
            "--tools read,grep,find,ls,tool_search"
            "--no-skills"
            "--no-context-files"
            "--no-extensions"
            "--extension builtin:mcp"
            "--extension builtin:tool-search"
            "--extension /pi/agent/extensions/stealth-provider.ts"
          ];
        };
        text = builtins.readFile ./etc/pi/run.sh;
      }))
    ]
  ) ++ [(
    # EMACS
    let
      origEpkgs = pkgs.emacsPackagesFor pkgs.emacs;
      epkgs = origEpkgs // {
        # NonGNU ELPA 1.88 includes a XEmacs-only test wrapper that requires
        # test-harness, which GNU Emacs does not provide. Keep normal checks.
        ebuild-mode = origEpkgs.ebuild-mode.overrideAttrs (old: {
          src = pkgs.runCommand "ebuild-mode-${old.version}.tar" {
            nativeBuildInputs = [ pkgs.gnutar ];
          } ''
            tar -xf ${old.src}
            rm ebuild-mode-${old.version}/test/xemacs-test-wrapper.el
            tar -cf $out ebuild-mode-${old.version}
          '';
        });
        bitwarden = origEpkgs.trivialBuild {
          pname = "bitwarden";
          version = sources."bitwarden.el".rev;
          src = sources."bitwarden.el";
        };
        consult-deft = origEpkgs.trivialBuild {
          pname = "consult-deft";
          src = sources.consult-deft;
          version = sources.consult-deft.rev;
          packageRequires = [ origEpkgs.consult ];
        };
        fringe-scale = origEpkgs.trivialBuild {
          pname = "fringe-scale";
          src = sources.emacs-fringe-scale;
          version = sources.emacs-fringe-scale.rev;
        };
        flycheck-posframe = origEpkgs.trivialBuild {
          pname = "flycheck-posframe";
          src = sources.flycheck-posframe;
          version = sources.flycheck-posframe.rev;
          packageRequires = [ origEpkgs.flycheck origEpkgs.posframe ];
        };
        hurl-mode = origEpkgs.trivialBuild {
          pname = "hurl-mode";
          src = sources.hurl-mode;
          version = sources.hurl-mode.rev;
        };
        # Bake lsp-use-plists=t into the byte/native compiled code
        # (lsp-mode reads LSP_USE_PLISTS at compile/load time).
        lsp-mode = origEpkgs.lsp-mode.overrideAttrs (old: {
          env = (old.env or { }) // {
            LSP_USE_PLISTS = "true";
          };
        });
      };
      initElLines = builtins.filter builtins.isString (builtins.split "\n" (builtins.readFile ../init.el));
      initElPkgs = (
        builtins.concatMap (
          line: let
            m = builtins.match ''^[ ]*:nixpkg[ ]+([0-9a-zA-Z_-]+).*'' line;
          in
            if ! (builtins.isNull m) then
              [epkgs.${builtins.elemAt m 0}]
            else []
        ) initElLines
      );
    in
      mkWrapper {
        name = "emacs";
        pkg = epkgs.emacsWithPackages (_: initElPkgs);
        envs = {
          # for magit
          GIT_CONFIG_GLOBAL = "${mkConfigDir ./etc/git}/config";
        };
      }
  )] ++ [

    (
      let
        # other options that are not chosen:
        # 1. override fishEnvPreInit: guarded by __fish_nixos_env_preinit_sourced once flag. So it does not work for subshell. Also for some reason the theme loading does not work here
        # 2. write script to etc/fish/conf.d/user.fish: it only works after installing to ~/.nix-profile/. Running ./result/bin/fish directly does not work
        wrapped = wrapWithProfileLauncher "fish" (pkgs.writeShellScriptBin "fish" ''
          exec ${pkgs.fish}/bin/fish -C "source ${mkConfigDir ./etc/fish}/config.fish" "$@"
        '');
      in pkgs.symlinkJoin {
        name = "fish";
        paths = [ wrapped pkgs.fish ];
      }
    )

    (mkWrapper {
      name = "notmuch";
      pkg = pkgs.notmuch;
      envs = {
        NOTMUCH_CONFIG = "${mkConfigDir ./etc/notmuch}/config";
      };
    })
    pkgs.notmuch.emacs

    (pkgs.librime.override {
      plugins = [
        pkgs.librime-lua
      ];
    })
    (pkgs.rime-ice.overrideAttrs (old: {
      patches = (old.patches or []) ++ [
        (pkgs.fetchpatch {
          url = "https://github.com/iDvel/rime-ice/pull/1622.patch";
          hash = "sha256-zrCbByeAk8iExgaLHM2sDHmKaNDcvq9/7sWsZpN0RuA=";
        })
      ];
    }))

    # https://github.com/microsoft/playwright-cli/blob/main/playwright-cli.js
    # it's a simple wrapper around playwright-core/lib/tools/cli-client/program
    # https://github.com/NixOS/nixpkgs/blob/master/pkgs/development/web/playwright/driver.nix
    # recover the "lib/node_modules" layout from "playwright" package (aka, playwright-core)
    (mkWrapper {
      name = "playwright-cli";
      pkg = (pkgs.writers.writeJSBin "playwright-cli" {
        libraries = [ (
          pkgs.runCommand "playwright-core" {} ''
            mkdir -p $out/lib/node_modules
            ln -s "${pkgs.playwright}" $out/lib/node_modules/playwright-core
         '') ];
        } ''
          const { program } = require('playwright-core/lib/tools/cli-client/program');
          program({});
        '');
      envs = {
        PLAYWRIGHT_BROWSERS_PATH = "${pkgs.playwright.browsers-chromium}";
        PLAYWRIGHT_MCP_BROWSER = "chromium";
        PLAYWRIGHT_MCP_OUTPUT_DIR = "/tmp/playwright-cli";
      };
    })

    pkgs.aliyun-cli
    pkgs.ansible
    pkgs.antigravity-cli
    pkgs.ast-grep
    pkgs.autojump
    pkgs.bash
    pkgs.bazel-buildtools  # buildifier
    # pkgs.bazelisk has a lite bin/sha256sum which may overrides coreutils
    (pkgs.runCommand "bazelisk" {} ''mkdir -p $out/bin && ln -s ${pkgs.bazelisk}/bin/bazelisk $out/bin/'')
    pkgs.bc
    pkgs.bind.dnsutils
    pkgs.binutils
    pkgs.bitwarden-cli
    pkgs.bubblewrap
    (pkgs.busybox.override { enableAppletSymlinks = false; })
    pkgs.cargo-sweep
    pkgs.cacert
    pkgs.chafa
    pkgs.clang-tools
    pkgs.coreutils
    # cpplint 2.0.2 tests fail on python 3.14 (DeprecationWarning in output breaks assertions)
    # NOTE: python packages map doCheck->doInstallCheck, so override doInstallCheck directly
    (pkgs.cpplint.overrideAttrs (old: { doInstallCheck = false; }))
    ((pkgs.curl.override { c-aresSupport = !pkgs.stdenv.isDarwin; }).overrideAttrs (old: {
      configureFlags = old.configureFlags ++ [ "--enable-ssls-export" ];
      # ssl cookie export, to support tls 0-RTT across commands
    }))
    pkgs.docker-client
    pkgs.docker-compose
    pkgs.dtrx
    pkgs.emacs-lsp-booster
    pkgs.fd
    pkgs.ffmpeg
    pkgs.file
    pkgs.findutils
    pkgs.flamegraph
    pkgs.fzf
    pkgs.gawk  # install as awk directly
    pkgs.gdb
    pkgs.gh
    pkgs.ghostty.terminfo
    pkgs.git
    pkgs.git-lfs
    pkgs.glab
    pkgs.gnugrep
    pkgs.gnupg
    pkgs.gnused
    pkgs.gnutar
    pkgs.go
    pkgs.go-jsonnet
    pkgs.golangci-lint
    pkgs.google-cloud-sdk
    pkgs.gopls
    pkgs.gzip
    pkgs.htop
    pkgs.httpie
    pkgs.hurl
    pkgs.ipatool
    pkgs.iperf
    pkgs.iproute2
    pkgs.jq
    pkgs.jujutsu
    pkgs.just
    pkgs.kimi-webbridge
    pkgs.kubectl
    pkgs.kubectl-node-shell
    pkgs.kustomize
    pkgs.lark-cli
    pkgs.less
    pkgs.lsof
    pkgs.ltrace
    pkgs.man
    pkgs.moreutils
    pkgs.mtr
    pkgs.mutagen
    pkgs.ncdu
    pkgs.neovim
    pkgs.niv
    pkgs.nix
    pkgs.nmap
    pkgs.nodejs
    pkgs.offlineimap
    pkgs.patch
    pkgs.pre-commit
    pkgs.procps
    pkgs.psmisc
    pkgs.pv
    pkgs.pwgen
    pkgs.pyright
    pkgs.python3Packages.markdown2
    # yes, do not enable mount in linux.
    # when enabled, it would use "fusermount3" in nix, which does not have setuid bit set.
    # when disabled, the feature is still present, but it would use system's fusermount3
    (pkgs.rclone.override { enableCmount = pkgs.stdenv.isDarwin; })
    pkgs.regclient
    pkgs.ripgrep
    pkgs.rsync
    pkgs.rustup
    pkgs.slirp4netns
    pkgs.socat
    pkgs.strace
    pkgs.tcpdump
    pkgs.time
    pkgs.tmux
    # pkgs.typescript is now the golang version: https://devblogs.microsoft.com/typescript/typescript-native-port/
    # it should replaces both pkgs.typescript_5 and pkgs.typescript-language-server
    # however, emacs lsp-mode does not support tsgo well enough for now: https://github.com/emacs-lsp/lsp-mode/issues/5081
    # let's use legacy typescript for now
    pkgs.typescript_5
    pkgs.typescript-language-server
    pkgs.typos-lsp
    pkgs.unrar
    pkgs.unzip
    pkgs.util-linux
    pkgs.uv
    pkgs.vmtouch
    pkgs.wget
    pkgs.whois
    pkgs.yubikey-manager
    pkgs.yubikey-personalization
  ]

  ++ pkgs.lib.map mkTreesitGrammar [
    "bash"
    "c"
    "c-sharp"
    "clojure"
    "cmake"
    "cpp"
    "css"
    "dart"
    "dockerfile"
    "elisp"
    "elixir"
    "glsl"
    "go"
    "gomod"
    "haskell"
    "heex"
    "html"
    "java"
    "javascript"
    "json"
    "kotlin"
    "lua"
    "make"
    "markdown"
    "markdown-inline"
    "nix"
    "org"
    "perl"
    "php"
    "proto"
    "python"
    "ruby"
    "rust"
    "scala"
    "scss"
    "sql"
    "toml"
    "tsx"
    "typescript"
    "typst"
    "wgsl"
    "yaml"
    "zig"
  ]

  ++ pkgs.lib.mapAttrsToList (_: v: v) myScripts;

  # similar to home-manager's programs.man.generateCaches
  # https://wiki.nixos.org/wiki/Apropos
  # 'fish' rely on this to complete 'man' cmd
  nativeBuildInputs = [ pkgs.man ];
  postBuild = ''
    if [ -d "$out/share/man" ]; then
      echo "MANDB_MAP $out/share/man $out/share/man" \
        > "$TMPDIR/man.conf"
      mandb \
        -C "$TMPDIR/man.conf" \
        --no-straycats \
        --create \
        "$out/share/man"
    fi
    '';

  # programs.man.generateCaches = true;
}
