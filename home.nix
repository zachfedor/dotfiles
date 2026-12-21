# Home Manager user configuration for zach.
#
# Passthrough-first (ADR-0001): existing dotfiles are placed verbatim from this
# repo. Content stays plain text, edited in-repo; Home Manager owns placement.
# Promote a config to a native module (programs.*) only when cross-OS branching
# or install/config coupling pays off.
#
# Placement methods used here:
#   - Store passthrough (`source = ./file`): file is copied into the read-only
#     nix store and symlinked in. Reproducible/pinned; edits apply on the next
#     `darwin-rebuild switch`. This is the default and the "nix way".
#   - Out-of-store symlink (`mkOutOfStoreSymlink`): symlink points straight at
#     the repo file; edits apply instantly, no rebuild. Used ONLY for ~/.config/doom
#     so the Emacs GUI (no DOOMDIR) and CLI (DOOMDIR) never diverge between
#     rebuilds (see ADR-0002 / issue 01).

{
  config,
  lib,
  pkgs,
  ...
}:

let
  # Derive from the HM-managed home dir so this is correct on both macOS
  # (/Users/zach) and NixOS (/home/zach).
  dotfiles = "${config.home.homeDirectory}/.dotfiles";

  # List of tree-sitter grammars for both Emacs and Neovim to install via Nix
  # rather than via Doom's install-at-runtime setup. Add new languages here
  # and each editor will pick it up, mapped using its attrset.
  tsGrammars = [
    "bash"
    "c"
    "clojure"
    "css"
    "go"
    "gomod"
    "html"
    "javascript"
    "typescript"
    "tsx"
    "json"
    "lua"
    "markdown"
    "markdown-inline"
    "nix"
    "python"
    "rust"
    "toml"
    "yaml"
    "vim"
    "vimdoc"
  ];
in
{
  home.stateVersion = "25.05";

  # --- CLI packages (issue 04d; migrated from install.sh FORMULAS, curated) ---
  # As each tool lands here it is removed from install.sh AND `brew uninstall`'d,
  # so the nix copy isn't shadowed on PATH (see brew-to-nix migration rule).
  home.packages =
    with pkgs;
    [
      # dev core
      git
      coreutils
      gnutar
      fd
      ripgrep
      silver-searcher
      tree
      tree-sitter
      editorconfig-core-c
      htop
      openssl
      pandoc
      p7zip
      # tree-sitter grammars
      (emacsPackages.treesit-grammars.with-grammars (
        g: map (n: g."tree-sitter-${n}") (lib.subtractLists [ "vimdoc" ] tsGrammars)
      ))
      # shell tooling
      shellcheck
      shfmt
      # global dev CLIs (issue 10 audit). Per-project toolchains live in devShells
      # (ADR-0004), NOT here — this is only the cross-project, invoke-anywhere set.
      gh
      jq
      flyctl
      wget
      ngrok
      # AI coding agent — the roadmap tooling used across this repo. Cross-platform;
      # unfree like ngrok above, so it rides the same allowUnfree the shared home.nix
      # already relies on. Replaces the ad-hoc `nix-shell -p claude-code` invocation.
      claude-code
      # thin global runtime fallback for scratch use; real projects pin versions in
      # their own devShell (ADR-0004), so no pyenv/rbenv/n and no language pile here.
      python3
      nodejs
      # Global LSP fallback for files outside any devShell (scratch files, repos
      # without a flake). A project's devShell still wins: envrc prepends it to
      # exec-path. Kept to languages edited everywhere, not per-project stacks.
      typescript
      typescript-language-server # JS/TS (ts-ls needs tsserver)
      vscode-langservers-extracted # HTML, CSS, JSON, ESLint
      pyright # Python, via Doom's +pyright
      bash-language-server # sh/bash (lsp-mode skips zsh)
      nil
      nixfmt # Nix
      yaml-language-server # YAML
      taplo # TOML
      # Emacs vterm build infra (issue 10): Doom compiles vterm-module.so on first
      # use via cmake + libtool + a C compiler. This is global Emacs infra (the
      # in-editor terminal), NOT project tooling, so it's the one cmake exception to
      # the devShell rule (ADR-0004). Cross-platform: vterm builds on both OSes.
      cmake
      libtool
      # secrets / containers / misc utilities (issue 10). docker-compose is a pure
      # client; the docker CLI client is added per-OS below (mac via colima, athena
      # via virtualisation.docker — neither wants the full insecure `docker` engine
      # package here).
      # aspell MUST ship with dictionaries: Doom's :checkers spell uses spell-fu,
      # which builds its wordlist ONLY from aspell — bare `aspell` (no dict) flags
      # every word as misspelled. aspellWithDicts is the single, cross-platform
      # (darwin + nixos) source of truth for the dictionary list on all hosts.
      _1password-cli
      docker-compose
      ncdu
      (aspellWithDicts (
        dicts: with dicts; [
          en
          en-computers
        ]
      ))
      tmux
      # NOTE: zimfw (zsh framework) is NOT listed here — it ships only zimfw.zsh
      # (no binary), pulled into the closure by the ZIM_FW_INIT fragment below.
      # Migrated off brew → nixpkgs on both OSes (issue 05a); the passthrough zshrc
      # no longer sources it from /opt/homebrew (mac) or linuxbrew (NixOS, absent).
      # NOTE: clojure/clojure-lsp/leiningen removed (issue 10) — Clojure is now a
      # per-project devShell toolchain (ADR-0004), not a global install.
      # misc
      lua
      ffmpeg
      gifsicle
      html-tidy
      # for fun
      nethack
      # NOTE: zork has no nixpkgs package — stays a brew formula (4e homebrew module).

      # terminal (binary; config is passthrough alacritty/). Cross-platform via nix.
      alacritty

      # fonts (issue 04e) — cross-platform via nix (macOS ~/Library/Fonts, NixOS
      # fontconfig). Nerd Fonts for editor/terminal glyphs + web-dev typefaces.
      nerd-fonts.fira-code
      nerd-fonts.hack
      nerd-fonts.symbols-only
      fira-code
      fira-sans
      fira-mono
      source-code-pro
      source-sans-pro
      source-serif-pro
      inconsolata
      lato
      lora
      merriweather
      merriweather-sans
      roboto
      vt323
    ]
    # Linux-only Doom/Emacs deps (issue 05d). macOS satisfies these natively
    # (system python; no X11 tools checked), so they're scoped to NixOS to keep
    # hestia untouched.
    #   - emacs30-pgtk: pure-GTK Emacs, right under Wayland/GNOME (mac keeps the
    #     emacs-plus@30 brew, issue 01). Doom itself stays hand-managed on both.
    #   - python3: `:lang python` module hard dep (doom doctor error).
    #   - xclip/xdotool/xwininfo: X11 clipboard/window tools a Doom module needs
    #     (doom doctor error). NOTE: these are X11; under Wayland they work only
    #     for XWayland. True Wayland clipboard would also want wl-clipboard —
    #     deferred (revisit with the Wayland/ricing work, #08).
    ++ lib.optionals pkgs.stdenv.isLinux [
      emacs30-pgtk
      # python3/nodejs are shared above now (issue 10 global fallback).
      xclip
      xdotool
      xwininfo
      # anki: nixpkgs only on Linux (qtwebengine is cached for x86_64-linux). On
      # macOS it has no aarch64-darwin cache and tries to build qtwebengine from
      # source, which fails — so hestia keeps the Homebrew cask instead.
      anki
    ]
    # macOS-only (issue 10): NS Emacs replaces the emacs-plus brew + d12frosted tap
    # (ADR-0005); blueutil is the bluetooth CLI driven by Hammerspoon scripts.
    ++ lib.optionals pkgs.stdenv.isDarwin [
      emacs30
      blueutil
      # pngpaste: clipboard→PNG for Doom org-download-clipboard (org image paste).
      pngpaste
      # colima: headless Linux VM backing the `docker` CLI on macOS (ADR-0006).
      # `colima start` once; athena uses native virtualisation.docker instead.
      # docker-client = the CLI only (no engine); colima provides the engine.
      colima
      docker-client
    ];

  # Make HM-installed fonts (nerd-fonts + typefaces above) discoverable by apps.
  # Required on NixOS; macOS font handling is native, so scope to Linux. (05c)
  fonts.fontconfig.enable = pkgs.stdenv.isLinux;

  # --- per-project dev environments (issue 04d; replaces mise) ---
  # nix-direnv + a project `.envrc` containing `use flake` build a pinned,
  # reproducible toolchain from that project's flake devShell and load it on cd.
  # This supersedes mise (runtime version manager) — chosen for reproducibility
  # and cross-machine parity over mise's looser version strings. See ADR (04d).
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
    config.global.hide_env_diff = true;
  };

  # --- Syncthing: sync the PARA tree across hestia + athena + mnemosyne (issue 06) ---
  # Cross-platform HM service (launchd on macOS, systemd on NixOS). Declarative —
  # nix is the source of truth (override* resets GUI drift on rebuild). Device IDs
  # are generated on first run; fill `settings.devices` + the folders once each
  # node's ID is known (incl. mnemosyne on the Synology). See 6c/6d.
  # Folders (option A): ~/gtd (control files), ~/projects, ~/areas, ~/resources —
  # all shared hestia+athena+mnemosyne (+ phone via mnemosyne WebDAV). ~/archive is
  # shared to the desktops + NAS too (need it locally to archive active work) but
  # NOT the phone — keep cold bulk off mobile.
  services.syncthing = {
    enable = true;
    overrideDevices = true;
    overrideFolders = true;
    settings = {
      devices = {
        hestia.id = "4KBA7WY-JFGPY2O-ELGHP34-W5C7QCA-YZ2VAHH-N6NNTAV-7ZFSMF2-ITGFSA3";
        athena.id = "AHKWQII-DUBS7FB-OZ5W6H6-IFUZEMA-QBLES57-UVSMK7N-HRUHPQO-2B544AQ";
        mnemosyne.id = "ZHAZDXG-6Z6MUBF-VN2LX76-ETQS56G-VYGKZMJ-ULIDTLN-3LYXUQH-5KFWUQO";
      };
      # All five folders share among the three Syncthing peers (the local device
      # is implicitly one of them — matches Syncthing's native config shape, so
      # this same block is correct on both hestia and athena). The phone is NOT a
      # Syncthing peer; it reaches gtd/projects/areas/resources via mnemosyne's
      # WebDAV (6f) — archive is simply not exposed there.
      folders =
        lib.genAttrs
          [
            "gtd"
            "projects"
            "areas"
            "resources"
            "archive"
            "books"
            "games"
          ]
          (name: {
            id = name;
            path = "${config.home.homeDirectory}/${name}";
            devices = [
              "hestia"
              "athena"
              "mnemosyne"
            ];
          });
    };
  };

  # --- Weekly Homebrew update check (see `scripts/brew-check`)
  # Leaves a ~/.cache/brew-reminder file when installed packages have newer
  # versions and zshrc prints it, if it exists.
  launchd.agents.brew-check = lib.mkIf pkgs.stdenv.isDarwin {
    enable = true;
    config = {
      ProgramArguments = [ "${dotfiles}/scripts/brew-check" ];
      # Mondays at 09:00
      StartCalendarInterval = [
        {
          Weekday = 1;
          Hour = 9;
          Minute = 0;
        }
      ];
    };
  };

  # --- neovim (backup editor; Emacs/Doom is primary, see issue 04b) ---
  # Native module (config-as-nix) by choice. Mirrors the Doom workflow's TOOLS
  # rather than its config: evil is native to (neo)vim, SPC leader, nord theme,
  # telescope≈vertico, nvim-tree≈treemacs, cmp≈corfu, which-key, treesitter.
  # Deliberately light — a capable fallback, not a second IDE.
  programs.neovim = {
    enable = true;
    viAlias = true;
    vimAlias = true;
    defaultEditor = false; # EDITOR stays vim per zshenv; this is a backup
    # 26.05 flipped these defaults to false; adopt the lean default explicitly
    # (a backup editor doesn't need ruby/python remote-plugin providers).
    withRuby = false;
    withPython3 = false;

    plugins = with pkgs.vimPlugins; [
      {
        # Curated grammar set instead of withAllGrammars
        plugin = nvim-treesitter.withPlugins (p: map (n: p.${n}) tsGrammars);
        type = "lua";
        # nvim-treesitter `main` branch (nixpkgs switched to it) removed the
        # `nvim-treesitter.configs` module and its highlight/indent options.
        # Parsers come from nix (withPlugins) and are already on the runtimepath,
        # so there's no :TSInstall step — just turn on Neovim's built-in
        # treesitter highlighting + indent per buffer via a FileType autocmd.
        config = ''
          vim.api.nvim_create_autocmd('FileType', {
            callback = function()
              pcall(vim.treesitter.start)
              vim.bo.indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
            end,
          })
        '';
      }
      {
        plugin = telescope-nvim;
        type = "lua";
        config = ''
          local t = require('telescope.builtin')
          vim.keymap.set('n', '<leader>ff', t.find_files, { desc = 'Find files' })
          vim.keymap.set('n', '<leader>fg', t.live_grep,  { desc = 'Grep' })
          vim.keymap.set('n', '<leader>fb', t.buffers,    { desc = 'Buffers' })
        '';
      }
      {
        plugin = nvim-tree-lua;
        type = "lua";
        config = ''
          require('nvim-tree').setup()
          vim.keymap.set('n', '<leader>op', '<cmd>NvimTreeToggle<cr>', { desc = 'Project tree' })
        '';
      }
      {
        plugin = lualine-nvim;
        type = "lua";
        config = "require('lualine').setup({ options = { theme = 'auto' } })";
      }
      {
        plugin = which-key-nvim;
        type = "lua";
        config = "require('which-key').setup()";
      }
      {
        plugin = todo-comments-nvim;
        type = "lua";
        config = "require('todo-comments').setup()";
      }
      {
        plugin = gitsigns-nvim;
        type = "lua";
        config = "require('gitsigns').setup()";
      }
      # completion (cmp ≈ corfu)
      cmp-nvim-lsp
      cmp-buffer
      cmp-path
      luasnip
      cmp_luasnip
      {
        plugin = nvim-cmp;
        type = "lua";
        config = ''
          local cmp = require('cmp')
          cmp.setup({
            snippet = { expand = function(a) require('luasnip').lsp_expand(a.body) end },
            mapping = cmp.mapping.preset.insert({
              ['<Tab>'] = cmp.mapping.select_next_item(),
              ['<S-Tab>'] = cmp.mapping.select_prev_item(),
              ['<CR>'] = cmp.mapping.confirm({ select = true }),
            }),
            sources = { { name = 'nvim_lsp' }, { name = 'luasnip' }, { name = 'buffer' }, { name = 'path' } },
          })
        '';
      }
    ];

    initLua = ''
      -- home-manager 26.05 installs plugins to ~/.local/share/nvim/site/pack/hm
      -- (native `start` packages) instead of wrapping them onto packpath via the
      -- nvim wrapper. Neovim sources start packages AFTER init.lua, but the
      -- per-plugin `config` snippets above are concatenated INTO init.lua — so
      -- their `require('plugin')` calls would run before the plugin is on the
      -- runtimepath and fail. Force-load all start packages up front so every
      -- plugin config below resolves. (initLua is emitted before plugin configs.)
      vim.cmd('packloadall')

      -- leader = SPC, matching Doom
      vim.g.mapleader = ' '
      vim.g.maplocalleader = ' '

      local o = vim.opt
      o.number = true
      o.relativenumber = true
      o.shiftwidth = 2          -- matches Doom evil-shift-width
      o.tabstop = 2
      o.expandtab = true
      o.smartindent = true
      o.ignorecase = true
      o.smartcase = true
      o.termguicolors = true
      o.clipboard = 'unnamedplus'
      o.undofile = true         -- persistent undo (writable state dir, unlike ~/.vim)
      o.signcolumn = 'yes'
      o.scrolloff = 5

      -- theme (issue 08 / ADR-0009): colors-current.lua is generated by
      -- scripts/theme-switch (sets vim.o.background + a handful of core
      -- highlight groups from the active base16 palette). pcall so a missing
      -- adapter (fresh clone, pre-rebuild) never aborts the rest of this config.
      local function zf_reload_theme()
        pcall(dofile, vim.fn.stdpath('config') .. '/colors-current.lua')
      end
      zf_reload_theme()

      -- a couple of Doom-ish leader maps
      vim.keymap.set('n', '<leader>bd', '<cmd>bdelete<cr>', { desc = 'Kill buffer' })
      vim.keymap.set('n', '<leader>w',  '<C-w>',            { desc = 'Window' })
      vim.keymap.set('n', '<leader>tr', zf_reload_theme,    { desc = 'Reload theme' })
    '';
  };

  # --- shell (zsh + zim) ---
  # zshrc is passthrough (verbatim), so it can't interpolate a nix store path.
  # HM writes the zimfw framework path into this fragment; zshrc sources it and
  # then `source "$ZIM_FW_INIT" init`. One path-free line, identical on both OSes
  # (replaces the old uname Darwin/Linux brew/linuxbrew case). See issue 05a.
  # zimfw is used by sourcing zimfw.zsh with an action ("init", "upgrade", …);
  # there is no `zimfw` binary. Export the path; zim's generated init.zsh defines
  # the `zimfw()` CLI function (baked with this store path) when zshrc sources it.
  xdg.configFile."zsh/zim-fw-init.zsh".text = ''
    export ZIM_FW_INIT="${pkgs.zimfw}/zimfw.zsh"
  '';

  home.file.".zshenv".source = ./zshenv;
  home.file.".zprofile".source = ./zprofile;
  home.file.".zshrc".source = ./zshrc;
  home.file.".zimrc".source = ./zimrc;
  home.file.".aliases".source = ./aliases;

  # --- git ---
  home.file.".gitconfig".source = ./gitconfig;
  home.file.".gitignore_global".source = ./gitignore_global;

  # --- ssh (native module; config declarative, keys stay manual/out-of-flake) ---
  # Generates ~/.ssh/config. Key generation + the keys themselves are NOT managed
  # here (secrets don't belong in the flake). UseKeychain is macOS-only — guard it
  # when the NixOS host is added (issue 05).
  programs.ssh = {
    enable = true;
    # 26.05 renamed `matchBlocks` → `settings` and dropped `extraOptions` (raw
    # OpenSSH directives now go inline under settings using their upstream names).
    # Opt out of the built-in defaults and define our own `settings."*"` so
    # nothing is silently dropped. (issue 10 channel bump; was 05c's matchBlocks.)
    enableDefaultConfig = false;
    settings."*" = {
      addKeysToAgent = "yes";
      identityFile = "~/.ssh/id_ed25519";
    }
    # UseKeychain is macOS-only (Apple keychain) — inline upstream directive,
    # guarded so athena (NixOS) doesn't get an invalid option.
    // lib.optionalAttrs pkgs.stdenv.isDarwin { UseKeychain = "yes"; };

    # --- per-host blocks: reach the home fabric by stable name (issue 13, slice 1)
    # Addressed by Tailscale MagicDNS short name (resolves anywhere on the tailnet,
    # survives IP churn). REQUIRES MagicDNS enabled on the tailnet (admin console →
    # DNS → "Enable MagicDNS"); it was off until issue 13 — with it off these short
    # names DO NOT resolve and you'd need the 100.x IPs instead. Tailnet base domain
    # is `taileba2b.ts.net`. Directive names are upstream OpenSSH/PascalCase (26.05
    # `settings` API); `*` sorts last so its global IdentityFile applies and these
    # only add User/HostName — no conflicting override.

    # athena (NixOS desktop) — Tailscale name. Folds in the "reserve athena static
    # IP + add Host block" loose end; the static-IP reservation is a router/DHCP
    # job, not home.nix — only the ssh alias lives here.
    settings."athena" = {
      HostName = "athena";
      User = "zach";
    };

    # mnemosyne (Synology NAS) — Tailscale name, NAS login user `nas`.
    settings."mnemosyne" = {
      HostName = "mnemosyne";
      User = "nas";
    };

    # argus (Raspberry Pi, NixOS post-migration) — Tailscale name, user `zach`.
    # Flipped off the old `pi@192.168.1.2` LAN path now that it's rebuilt.
    settings."argus" = {
      HostName = "argus";
      User = "zach";
    };
  };

  # --- terminal multiplexer ---
  home.file.".tmux.conf".source = ./tmux.conf;

  # vim dropped (issue 04b): neovim is the backup editor, and its viAlias/vimAlias
  # make `vi`/`vim` launch nvim. Old vimrc/.vim removed from the repo.

  # --- theme switching (issue 08 / ADR-0009) ---
  # scripts/theme-switch (self-authored, no external theming CLI — see the
  # ADR for why) reads theme/schemes/*.yaml and writes the three adapter files
  # directly: ~/.config/alacritty/colors.toml, ~/.config/nvim/colors-current.lua,
  # and doom/themes/theme-colors.el (all gitignored, pure generated output).
  # scripts/ is already on PATH (zprofile's DOTFILES_BIN), so nothing to place
  # here beyond bootstrapping the default on a fresh host.
  # Only on a genuinely fresh host (no state file yet) — must NOT re-run this
  # on every rebuild, or it stomps whatever family/variant is actually active.
  home.activation.themeDefault = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [[ ! -f "$HOME/.local/state/theme/current" ]]; then
      $DRY_RUN_CMD ${pkgs.python3}/bin/python3 ${dotfiles}/scripts/theme-switch onedark
    fi
  '';

  # --- alacritty (XDG) ---
  # File-level (not directory-level) passthrough: theme-switch writes
  # colors.toml into this same directory at runtime (issue 08 / ADR-0009),
  # which needs ~/.config/alacritty to be a real directory, not a symlink into
  # the read-only nix store.
  xdg.configFile."alacritty/alacritty.toml".source = ./alacritty/alacritty.toml;

  # Install the alacritty terminfo into ~/.terminfo, which ncurses searches by
  # DEFAULT (HOME is always set, even by launchd). GUI Alacritty launched from
  # /Applications/Nix Apps starts zsh with TERM=alacritty but a bare launchd env
  # (no TERMINFO_DIRS yet), so zsh's startup terminal init can't find the entry
  # in the nix profile and emits "can't find terminal definition for alacritty",
  # leaving the shell with broken capabilities (garbled redraw / autosuggest).
  # Compiling to ~/.terminfo removes the launch-order dependency. Vendored source
  # in alacritty/alacritty.info so this is self-contained + reproducible.
  home.activation.alacrittyTerminfo = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    $DRY_RUN_CMD ${pkgs.ncurses}/bin/tic -x -o "$HOME/.terminfo" \
      ${./alacritty/alacritty.info}
  '';

  # --- hammerspoon (macOS-only app; NixOS window mgmt → future hyprland issue) ---
  home.file.".hammerspoon" = lib.mkIf pkgs.stdenv.isDarwin { source = ./hammerspoon; };

  # --- pi coding agent: local-model catalog (issue 17) ---
  # Declares the Ollama provider + local model roster (qwen3/llama3.1/qwen2.5-coder)
  # for Pi. File-level (not directory-level) passthrough is required: Pi writes its
  # own runtime state — auth.json, sessions/, models-store.json, the gondolin
  # extension — into ~/.pi/agent/, so that dir must stay real, not a store symlink.
  # Pi only ever *reads* models.json, so a read-only store symlink is fine.
  # Linux-guarded because pi-coding-agent + the Vulkan Ollama service are athena-only
  # (see hosts/athena); argus is the only other Linux host and never runs Pi, so the
  # file is inert there. The Gondolin extension install stays imperative
  # (scripts/install-gondolin) — nix can't own that writable npm tree.
  home.file.".pi/agent/models.json" = lib.mkIf pkgs.stdenv.isLinux { source = ./pi/models.json; };

  # --- doom: emacs install symlink + private config (both out-of-store) ---
  # ~/.emacs.d → the hand-cloned doomemacs install. Doom itself stays imperative
  # (NOT nix-managed; ADR-0002): you `git clone` doomemacs into ~/code and run
  # `doom install`/`doom sync`/`doom env` yourself (see docs/new-host.md). This is
  # only the declarative symlink — it dangles until the clone exists, which is
  # fine since cloning is a bootstrap step.
  home.file.".emacs.d".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/code/doomemacs";

  # ~/.config/doom → private config in this repo, out-of-store so the Emacs GUI
  # (no DOOMDIR) and CLI (DOOMDIR) never diverge between rebuilds (issue 01).
  xdg.configFile."doom".source = config.lib.file.mkOutOfStoreSymlink "${dotfiles}/doom";
}
