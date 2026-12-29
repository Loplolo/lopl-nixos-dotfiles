{
  pkgs,
  pkgs-stable,
  ...
}: let
  discord = pkgs.discord.override {
    unwrappedDiscord = pkgs.discord.unwrappedDiscord.overrideAttrs (old: {
      nativeBuildInputs = old.nativeBuildInputs ++ [pkgs.jq];
      postInstall =
        (old.postInstall or "")
        + ''
          for app in $out/opt/*/; do
            jq --arg root "''${app}modules" '. + { disableUpdater: true, localModulesRoot: $root }' \
              "$app/resources/build_info.json" > build_info.json
            install -m444 build_info.json "$app/resources/build_info.json"
          done
        '';
    });
  };
in {
  programs.info.enable = true;

  programs.obs-studio = {
    enable = true;
    plugins = with pkgs.obs-studio-plugins; [
      obs-backgroundremoval
      obs-pipewire-audio-capture
      obs-gstreamer
    ];
  };

  home.packages = with pkgs; [
    # System
    fastfetch
    freenect
    htop
    i7z
    jack2
    openal
    pavucontrol
    xwiimote

    # Desktop
    arandr
    flameshot
    maim
    wmctrl
    xdotool
    xsel

    # Files
    (thunar.override {
      thunarPlugins = [
        thunar-archive-plugin
        thunar-volman
        thunar-media-tags-plugin
      ];
    })
    p7zip
    unrar
    unzip
    xarchiver
    zip

    # Tools
    ffmpeg
    imagemagick
    jq
    pandoc
    pv
    tmux
    tree
    ttyper
    yt-dlp

    # Security
    age
    openvpn
    sops
    ssh-to-age

    # Virtualization
    appimage-run
    distrobox
    pkgs-stable.steam-run
    qemu
    quickemu
    virt-manager

    # Nix
    update-nix-fetchgit

    # Development
    android-studio
    android-tools
    dbeaver-bin
    drawio
    godot
    gurobi
    octaveFull
    pkg-config
    plantuml
    unityhub
    vscode
    opencode
    exercism

    # Info Manuals
    nix-pills-info
    sicp-info

    # Writing
    libreoffice
    pkgs-stable.zotero
    typst

    # Reading
    calibre
    wike

    # Notes
    anki
    obsidian
    xournalpp

    # Browser
    chromium
    tor-browser

    # File Sharing
    localsend
    nicotine-plus
    qbittorrent

    # Communication
    signal-desktop
    discord
    element-desktop
    teams-for-linux
    telegram-desktop
    ayugram-desktop
    thunderbird
    meshtastic

    # Graphics
    feh
    gimp
    imv
    inkscape
    krita
    libresprite

    # 3D
    blender
    blockbench
    freecad
    orca-slicer

    # Maps
    qgis

    # Audio and Video
    cheese
    cmus
    kdePackages.kdenlive
    mpv
    qmmp
    reaper
    strawberry

    # Wine
    alcom
    faugus-launcher
    pkgs-stable.bottles
    pkgs-stable.wineWow64Packages.staging
    pkgs-stable.winetricks
    umu-launcher

    # Emulation
    ppsspp
    (retroarch.withCores (
      cores:
        with cores; [
          flycast
          beetle-gba
          desmume
          dolphin
          citra
          dosbox
          mesen
          snes9x
          pcsx2
        ]
    ))

    # Games
    deadlock-mod-manager
    gamemode
    gzdoom
    nethack
    openarena
    openttd
    vintagestoryPackages.latest
    vintagestoryPackages.rustique
    xonotic-glx
    (olympus.override {celesteWrapper = "steam-run";})
    prismlauncher
    r2mod_cli

    # Quake Engines
    darkplaces
    fteqw
    ironwail
    qss-m
    quakespasm

    # Quake Modding
    ericw-tools
    paktool
    slade
    trenchbroom-appimage

    # Fonts
    fira-code
    font-awesome_6
    nerd-fonts.symbols-only
    noto-fonts
  ];
}
