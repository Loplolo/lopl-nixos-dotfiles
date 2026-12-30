{config, ...}: {
  services.searx = {
    enable = true;
    environmentFile = config.sops.templates."searxng-env".path;
    settings = {
      use_default_settings = true;
      general.instance_name = "searx";
      server = {
        bind_address = "127.0.0.1";
        port = 8888;
        secret_key = "$SEARXNG_SECRET";
        limiter = false;
        image_proxy = false;
      };
      search = {
        safe_search = 0;
        autocomplete = "";
        default_lang = "";
        formats = [
          "html"
          "json"
        ];
      };
      engines = [
        {
          name = "google";
          disabled = true;
        }
        {
          name = "bing";
          disabled = true;
        }
        {
          name = "qwant";
          disabled = true;
        }
        {
          name = "startpage";
          disabled = true;
        }
        {
          name = "yahoo";
          disabled = true;
        }
      ];
    };
  };

  sops.secrets."searxng-secret" = {};

  sops.templates."searxng-env" = {
    mode = "0400";
    restartUnits = ["searx.service"];
    content = ''
      SEARXNG_SECRET=${config.sops.placeholder."searxng-secret"}
    '';
  };
}
