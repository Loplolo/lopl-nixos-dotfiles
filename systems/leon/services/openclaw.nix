{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: let
  telegramUserId = 209097179;

  gatewayUser = "openclaw";
  gatewayGroup = "openclaw";

  alert = import ../alert.nix {inherit config pkgs;};

  wrappers = import ../openclaw/wrappers.nix {inherit pkgs lib;};

  searxngPlugin = inputs.nix-openclaw.packages.${pkgs.stdenv.hostPlatform.system}.openclaw-runtime-plugin-searxng;

  workspaceFiles = pkgs.runCommand "openclaw-workspace-files" {} ''
    mkdir -p $out
    cp ${../workspace/SOUL.md} $out/SOUL.md
    cp ${../workspace/IDENTITY.md} $out/IDENTITY.md
    cp ${../workspace/USER.md} $out/USER.md
    cp ${../workspace/TOOLS.md} $out/TOOLS.md
    cat ${../workspace/AGENTS.md} > $out/AGENTS.md
    printf '\n\n## Tools\n\n' >> $out/AGENTS.md
    cat ${../workspace/TOOLS.md} >> $out/AGENTS.md
  '';
in {
  imports = [inputs.nix-openclaw.nixosModules.openclaw-gateway];

  lopl.proxies.openclaw = 18789;

  nixpkgs.overlays = [inputs.nix-openclaw.overlays.default];

  services.openclaw-gateway = {
    enable = true;
    user = gatewayUser;
    group = gatewayGroup;
    stateDir = "/var/lib/openclaw";

    environmentFiles = [config.sops.templates."openclaw-env".path];

    environment = {
      OPENCLAW_NIX_MODE = "1";
      NC_BASE_URL = "https://cloud.lopl.dev";
      NC_USER = "lopl";
      MICROBIN_URL = "https://bin.lopl.dev";
      MICROBIN_USER = "lopl";
      SEARXNG_BASE_URL = "http://127.0.0.1:8888";
      IMMICH_URL = "http://127.0.0.1:2283";
      NAVIDROME_URL = "http://127.0.0.1:4533";
      MAIL_PORT = "993";
    };

    servicePath = [
      wrappers.homelab-status
      wrappers.homelab-notes
      wrappers.homelab-nc
      wrappers.homelab-microbin
      wrappers.homelab-immich
      wrappers.homelab-navidrome
      wrappers.homelab-restic
      wrappers.homelab-brief
      wrappers.homelab-rss
      wrappers.homelab-qr
      wrappers.homelab-ports
      wrappers.homelab-net
      wrappers.homelab-download
      wrappers.homelab-convert
      wrappers.homelab-ocr
      wrappers.homelab-gen
      wrappers.homelab-checksum
      wrappers.homelab-weather
      wrappers.homelab-reverse
      wrappers.homelab-mail
      wrappers.homelab-maps
      wrappers.homelab-finance
      pkgs.ffmpeg
      pkgs.yt-dlp
      pkgs.pandoc
      pkgs.imagemagick
      pkgs.tesseract
      pkgs.qrencode
      pkgs.jq
      pkgs.curl
      pkgs.python3
    ];

    config = {
      gateway = {
        mode = "local";
        bind = "loopback";
        publicOrigin = "https://openclaw.lopl.dev";
        trustedProxies = ["127.0.0.1" "::1"];
        tailscale = {
          mode = "off";
        };
        auth = {
          mode = "token";
          token = {
            source = "file";
            provider = "gateway";
            id = "value";
          };
        };
      };

      secrets.providers.gateway = {
        source = "file";
        mode = "singleValue";
        path = config.sops.templates."openclaw-gateway-token".path;
      };

      channels.telegram = {
        enabled = true;
        tokenFile = config.sops.templates."openclaw-tg-token".path;
        dmPolicy = "allowlist";
        allowFrom = [telegramUserId];
        mediaMaxMb = 20;
      };

      commands = {
        ownerAllowFrom = ["telegram:${toString telegramUserId}"];
      };

      agents.defaults = {
        skipBootstrap = true;
        mediaMaxMb = 20;
        model = {
          primary = "openrouter/particle-ai/particle-1:free";
          fallbacks = [
            "openrouter/nvidia/nemotron-3-nano-omni-30b-a3b-reasoning:free"
            "openrouter/nvidia/nemotron-3.5-super-vl:free"
            "openrouter/openrouter/free"
          ];
        };
        models = {
          "openrouter/particle-ai/particle-1:free" = {};
          "openrouter/nvidia/nemotron-3-nano-omni-30b-a3b-reasoning:free" = {};
          "openrouter/nvidia/nemotron-3.5-super-vl:free" = {};
          "openrouter/openrouter/free" = {};
        };
        imageModel = {
          primary = "openrouter/particle-ai/particle-1:free";
          fallbacks = [
            "openrouter/nvidia/nemotron-3.5-super-vl:free"
          ];
        };
      };

      cron = {
        enabled = true;
        delivery = {
          channel = "telegram";
          to = "209097179";
        };
      };

      plugins = {
        load.paths = ["${searxngPlugin}"];
        entries.searxng.enabled = true;
      };

      tools.web.search = {
        enabled = true;
        provider = "searxng";
        maxResults = 5;
        timeoutSeconds = 30;
      };
    };
  };

  sops.secrets = {
    "openrouter-api-key" = {};
    "openclaw-nextcloud-password" = {};
    "openclaw-gateway-token" = {};
    "immich-api-key" = {};
    "navidrome-api-key" = {};
    "mxroute-imap-host" = {};
    "mxroute-user" = {};
    "mxroute-mail-password" = {};
  };

  sops.templates = {
    "openclaw-env" = {
      mode = "0400";
      restartUnits = ["openclaw-gateway.service"];
      content = ''
        OPENCLAW_GATEWAY_TOKEN=${config.sops.placeholder."openclaw-gateway-token"}
        OPENROUTER_API_KEY=${config.sops.placeholder."openrouter-api-key"}
        NC_APP_PASSWORD=${config.sops.placeholder."openclaw-nextcloud-password"}
        IMMICH_API_KEY=${config.sops.placeholder."immich-api-key"}
        NAVIDROME_API_KEY=${config.sops.placeholder."navidrome-api-key"}
        MAIL_IMAP_HOST=${config.sops.placeholder."mxroute-imap-host"}
        MAIL_USER=${config.sops.placeholder."mxroute-user"}
        MAIL_PASSWORD=${config.sops.placeholder."mxroute-mail-password"}
      '';
    };
    "openclaw-gateway-token" = {
      mode = "0400";
      owner = gatewayUser;
      group = gatewayGroup;
      restartUnits = ["openclaw-gateway.service"];
      content = config.sops.placeholder."openclaw-gateway-token";
    };
    "openclaw-tg-token" = {
      mode = "0400";
      owner = gatewayUser;
      group = gatewayGroup;
      restartUnits = ["openclaw-gateway.service"];
      content = config.sops.placeholder."tg-homelab-bot-token";
    };
  };

  systemd.services.openclaw-workspace = {
    description = "Install OpenClaw workspace files";
    wantedBy = ["multi-user.target"];
    before = ["openclaw-gateway.service"];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    path = [pkgs.coreutils];
    script = ''
      set -euo pipefail
      install -d -m 0750 -o ${gatewayUser} -g ${gatewayGroup} /var/lib/openclaw/workspace
      rm -f /var/lib/openclaw/workspace/AGENTS.md /var/lib/openclaw/workspace/SOUL.md /var/lib/openclaw/workspace/IDENTITY.md /var/lib/openclaw/workspace/USER.md /var/lib/openclaw/workspace/TOOLS.md
      for f in AGENTS.md SOUL.md IDENTITY.md USER.md TOOLS.md; do
        install -m 0640 -o ${gatewayUser} -g ${gatewayGroup} "${workspaceFiles}/$f" "/var/lib/openclaw/workspace/$f"
      done
    '';
  };

  environment.systemPackages = [pkgs.openclaw];

  systemd.services.openclaw-gateway.after = [
    "openclaw-workspace.service"
  ];
  systemd.services.openclaw-gateway.restartTriggers = [workspaceFiles];

  systemd.services.openclaw-notes-read = {
    description = "Allow openclaw to traverse /home/lopl (read-only Notes)";
    wantedBy = ["multi-user.target"];
    after = ["systemd-tmpfiles-setup.service"];
    serviceConfig.Type = "oneshot";
    path = [pkgs.acl];
    script = ''
      set -euo pipefail
      setfacl -m u:${gatewayUser}:X /home/lopl
    '';
  };

  systemd.services.openclaw-notes-write = {
    description = "Create and allow openclaw to write TODO.org, spese.org and inbox";
    wantedBy = ["multi-user.target"];
    after = ["systemd-tmpfiles-setup.service"];
    serviceConfig.Type = "oneshot";
    path = [
      pkgs.acl
      pkgs.coreutils
    ];
    script = ''
      set -euo pipefail
      N=/home/lopl/Documents/Notes
      for f in TODO.org spese.org; do
        if [ ! -e "$N/$f" ]; then
          install -m 0644 -o lopl -g users /dev/null "$N/$f"
        fi
        setfacl -m u:${gatewayUser}:rw- "$N/$f"
      done
      mkdir -p "$N/inbox"
      setfacl -m u:${gatewayUser}:rwx "$N/inbox"
      setfacl -m d:u:${gatewayUser}:rwx "$N/inbox"
    '';
  };

  systemd.services.openclaw-notes-acl = {
    description = "Reapply write ACLs on TODO.org, spese.org and inbox";
    serviceConfig.Type = "oneshot";
    path = [pkgs.acl];
    script = ''
      set -euo pipefail
      N=/home/lopl/Documents/Notes
      for f in TODO.org spese.org; do
        if [ -e "$N/$f" ]; then
          setfacl -m u:${gatewayUser}:rw- "$N/$f"
        fi
      done
      if [ -d "$N/inbox" ]; then
        setfacl -m u:${gatewayUser}:rwx "$N/inbox"
        setfacl -m d:u:${gatewayUser}:rwx "$N/inbox"
      fi
    '';
  };

  systemd.timers.openclaw-notes-acl = {
    wantedBy = ["timers.target"];
    timerConfig.OnCalendar = "*:0/30";
  };

  systemd.services.openclaw-music-write = {
    description = "Allow openclaw to write into /mnt/media/music";
    wantedBy = ["multi-user.target"];
    after = ["media-permissions.service"];
    serviceConfig.Type = "oneshot";
    path = [
      pkgs.acl
      pkgs.findutils
    ];
    script = ''
      set -euo pipefail
      [ -d /mnt/media/music ] || exit 0
      setfacl -R -m u:${gatewayUser}:rwX /mnt/media/music
      find /mnt/media/music -type d -exec setfacl -m d:u:${gatewayUser}:rwX {} +
    '';
  };

  systemd.services.openclaw-restic-audit = {
    description = "Write restic audit report for openclaw";
    wantedBy = ["multi-user.target"];
    serviceConfig.Type = "oneshot";
    path = [
      pkgs.restic
      pkgs.jq
      pkgs.coreutils
    ];
    script = ''
      set -euo pipefail
      export RESTIC_REPOSITORY=/var/backup/restic/nextcloud
      export RESTIC_PASSWORD_FILE=${config.sops.secrets."restic-password".path}
      snaps=$(restic snapshots --json 2>/dev/null || echo '[]')
      count=$(printf '%s' "$snaps" | jq 'length' 2>/dev/null || echo 0)
      latest=$(printf '%s' "$snaps" | jq -r 'if length>0 then (max_by(.time)|.time) else "" end' 2>/dev/null || echo "")
      generated=$(date -u +%Y-%m-%dT%H:%M:%SZ)
      tmp=$(mktemp)
      jq -n --argjson count "$count" --arg latest "$latest" --arg generated "$generated" '{snapshot_count:$count, latest_snapshot:$latest, generated:$generated}' > "$tmp"
      install -m 0640 -o ${gatewayUser} -g ${gatewayGroup} "$tmp" /var/lib/openclaw/restic-audit.json
      rm -f "$tmp"
    '';
  };

  systemd.timers.openclaw-restic-audit = {
    wantedBy = ["timers.target"];
    timerConfig = {
      OnCalendar = "*-*-* 05,17:00:00";
      Persistent = true;
    };
  };

  systemd.services.openclaw-brief = {
    description = "Daily brief via Telegram";
    environment = {
      NC_BASE_URL = "https://cloud.lopl.dev";
      NC_USER = "lopl";
    };
    serviceConfig = {
      Type = "oneshot";
      EnvironmentFile = [config.sops.templates."openclaw-env".path];
    };
    path = [
      wrappers.homelab-brief
      alert
      pkgs.coreutils
    ];
    script = ''
      set -euo pipefail
      homelab-brief | security-alert
    '';
  };

  systemd.timers.openclaw-brief = {
    wantedBy = ["timers.target"];
    timerConfig = {
      OnCalendar = "*-*-* 07:30:00";
      Persistent = true;
    };
  };
}
