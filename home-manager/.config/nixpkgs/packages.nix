{
  lib,
  pkgs,
  isDarwin,
  isLinux,
  profile,
}:
let
  isMinimal = profile == "minimal";
  isFull = profile == "full";
  whenNotMinimal = lib.optionals (!isMinimal);
  whenFull = lib.optionals isFull;
  my-emacs = pkgs.emacs.pkgs.withPackages (p: [
    p.vterm
    (p.treesit-grammars.with-grammars (g: [
      g.tree-sitter-rust
      g.tree-sitter-typescript
      g.tree-sitter-tsx
    ]))
  ]);
  wayland-packages = whenFull (
    with pkgs;
    [
      firefox
    ]
  );
  linuxPackages =
    whenFull (
      with pkgs;
      [
        keepassxc
        kitty
        vlc
      ]
    )
    ++ wayland-packages;
  darwinPackages = with pkgs; [
    # Prefer macOS core utilities, sed, and rsync for native flag and
    # metadata semantics.
    findutils
    gnugrep
    gawk
    diffutils
    gnutar
    patch

    file
    less
    gzip
    bzip2

    pinentry_mac
  ];
  languageServers = with pkgs; [
    basedpyright
    nixd
    ruff
  ];
  sharedPackages =
    with pkgs;
    [
      bash
      curl
      htop
      vim
      watch
      wget
      mosh
      rosh
      nixpkgs-review
      gh
      tea
      (ranger.overridePythonAttrs { pname = "ranger-fm"; })
      croc
    ]
    ++ (whenNotMinimal ([
      # CLI tools (headless + full)
      agent-deck
      codex
      bat
      borgbackup
      gnumake
      jq
      just
      nixfmt
      nix-output-monitor
      poppler-utils
      ripgrep
      sqlite
      stow
      tldr
      tree
      zip
    ]))
    ++ (whenFull (
      [
        # Development tools (full only)
        (aspellWithDicts (d: [ d.en ]))
        dejavu_fonts
        ffmpeg
        (pkgs.nerd-fonts.jetbrains-mono)
        imagemagick
        my-emacs
        nodejs
        (import ./python-packages.nix { inherit pkgs; })
        tree-sitter
        typst
        yt-dlp
      ]
      ++ languageServers
    ));
in
sharedPackages ++ (lib.optionals isLinux linuxPackages) ++ (lib.optionals isDarwin darwinPackages)
