{
  pkgs,
  lib,
}: let
  mk = name: runtimeInputs: file:
    pkgs.writeShellApplication {
      inherit name runtimeInputs;
      text = builtins.readFile file;
    };

  homelabNc =
    mk "homelab-nc" (with pkgs; [
      curl
      python3
      jq
      coreutils
      gnugrep
      gnused
      gawk
    ])
    ./bin/homelab-nc.sh;
in {
  homelab-status =
    mk "homelab-status" (with pkgs; [
      coreutils
      gawk
      gnugrep
      procps
      util-linux
      systemd
      curl
      jq
      findutils
      tailscale
    ])
    ./bin/homelab-status.sh;

  homelab-notes =
    mk "homelab-notes" (with pkgs; [
      ripgrep
      coreutils
      findutils
    ])
    ./bin/homelab-notes.sh;

  homelab-nc = homelabNc;

  homelab-microbin =
    mk "homelab-microbin" (with pkgs; [
      curl
      coreutils
      jq
    ])
    ./bin/homelab-microbin.sh;

  homelab-immich =
    mk "homelab-immich" (with pkgs; [
      curl
      coreutils
      jq
    ])
    ./bin/homelab-immich.sh;

  homelab-navidrome =
    mk "homelab-navidrome" (with pkgs; [
      curl
      coreutils
      jq
    ])
    ./bin/homelab-navidrome.sh;

  homelab-restic =
    mk "homelab-restic" (with pkgs; [
      coreutils
      jq
    ])
    ./bin/homelab-restic.sh;

  homelab-brief =
    mk "homelab-brief" (
      (with pkgs; [
        coreutils
        gnugrep
      ])
      ++ [homelabNc]
    )
    ./bin/homelab-brief.sh;

  homelab-rss =
    mk "homelab-rss" (with pkgs; [
      python3
      curl
      coreutils
      gnugrep
      gnused
      gawk
      findutils
    ])
    ./bin/homelab-rss.sh;

  homelab-qr =
    mk "homelab-qr" (with pkgs; [
      qrencode
      coreutils
    ])
    ./bin/homelab-qr.sh;

  homelab-ports =
    mk "homelab-ports" (with pkgs; [
      iproute2
      systemd
      coreutils
      gawk
    ])
    ./bin/homelab-ports.sh;

  homelab-net =
    mk "homelab-net" (with pkgs; [
      iputils
      speedtest-cli
      coreutils
    ])
    ./bin/homelab-net.sh;

  homelab-download =
    mk "homelab-download" (with pkgs; [
      yt-dlp
      ffmpeg
      curl
      python3
      coreutils
      findutils
    ])
    ./bin/homelab-download.sh;

  homelab-convert =
    mk "homelab-convert" (with pkgs; [
      imagemagick
      ffmpeg
      pandoc
      coreutils
    ])
    ./bin/homelab-convert.sh;

  homelab-ocr =
    mk "homelab-ocr" (with pkgs; [
      tesseract
      coreutils
    ])
    ./bin/homelab-ocr.sh;

  homelab-gen =
    mk "homelab-gen" (with pkgs; [
      openssl
      util-linux
      coreutils
    ])
    ./bin/homelab-gen.sh;

  homelab-checksum =
    mk "homelab-checksum" (with pkgs; [
      coreutils
    ])
    ./bin/homelab-checksum.sh;

  homelab-weather =
    mk "homelab-weather" (with pkgs; [
      curl
      jq
      coreutils
    ])
    ./bin/homelab-weather.sh;

  homelab-reverse =
    mk "homelab-reverse" (with pkgs; [
      curl
      python3
      jq
      coreutils
    ])
    ./bin/homelab-reverse.sh;

  homelab-mail =
    mk "homelab-mail" (with pkgs; [
      python3
      coreutils
    ])
    ./bin/homelab-mail.sh;

  homelab-maps = pkgs.writeShellApplication {
    name = "homelab-maps";
    runtimeInputs = with pkgs; [
      python3
      curl
      coreutils
    ];
    text = ''
      exec python3 ${./bin/homelab-maps.py} "$@"
    '';
  };

  homelab-finance = pkgs.writeShellApplication {
    name = "homelab-finance";
    runtimeInputs = [
      (pkgs.python3.withPackages (ps: [ps.openpyxl]))
      pkgs.curl
      pkgs.coreutils
    ];
    text = ''
      exec python3 ${./bin/homelab-finance.py} "$@"
    '';
  };
}
