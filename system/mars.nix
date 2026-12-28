{
  config,
  pkgs,
  foundry,
  ...
}:
{
  imports = [
    # Include the results of the hardware scan.
    ./mars-hardware.nix
    ./common.nix
    ./graphical.nix
    ./applications/immich
    ./applications/copyparty
    ./applications/journal-gen
    ./applications/organice
    # TODO: enable once the fail-chor collaborators agree (applications/opencode/SETUP.org)
    # ./applications/opencode
    foundry.nixosModules.foundryvtt
  ];

  # Bootloader.
  boot = {
    extraModulePackages = with config.boot.kernelPackages; [ v4l2loopback ];
    kernelModules = [ "v4l2loopback" ];
    extraModprobeConfig = ''
      options v4l2loopback devices=1 video_nr=1 card_label="OBS Cam" exclusive_caps=1
    '';
  };
  security.polkit.enable = true;

  # Disable suspend when laptop lid is closed
  services.logind.settings.Login.HandleLidSwitch = "ignore";
  boot.kernelParams = [ "consoleblank=60" ];

  sops.secrets = {
    "mars/ssh/key".owner = "mjs";
    "mars/sol/key".owner = "mjs";
    "mars/tailscale".owner = "mjs";
    "nextdns/config".owner = "root";
    "caddy/envfile".owner = "caddy";
    "copyparty/mjs".owner = "copyparty";
  };

  hardware.keyboard.qmk.enable = true;
  networking.hostName = "mars"; # Define your hostname.
  services.journal-gen = {
    enable = true;
    orgDir = "/var/lib/copyparty/data/journal";
    outputDir = "/var/lib/copyparty/data/supernote/style";
    calendar = "20:30";
  };

  services = {
    tailscale = {
      extraUpFlags = [ "--ssh" ];
      authKeyFile = config.sops.secrets."mars/tailscale".path;
    };
    foundryvtt = {
      enable = true;
      hostName = "schwennesen.org";
      # TODO: Update foundry to v14 after Delian Tomb
      package = (pkgs.callPackage "${foundry}/pkgs/foundryvtt" { }).overrideAttrs (
        old:
        old
        // {
          majorVersion = "13";
          releaseType = "stable";
        }
      );
      proxySSL = true;
      proxyPort = 443;
    };
    caddy = {
      enable = true;
      package = pkgs.caddy.withPlugins {
        plugins = [ "github.com/caddy-dns/porkbun@v0.3.1" ];
        hash = "sha256-YwOZ6e/k4kHk1b88MOejEr0Oa610ogeGPZc0QJxfek8=";
      };
      environmentFile = "${config.sops.secrets."caddy/envfile".path}";
      extraConfig = ''
        (ts_host) {
            bind {env.TAILNET_IP}

            @blocked not remote_ip 100.64.0.0/10

            tls {
                resolvers 1.1.1.1 8.8.8.8
                dns porkbun {
                    api_key {env.PORKBUN_API_KEY}
                    api_secret_key {env.PORKBUN_API_PASSWORD}
                }
                propagation_delay 60s
                propagation_timeout 5m
            }

            respond @blocked "Unauthorized" 403
        }
      '';
      virtualHosts = {
        "photos.schwennesen.org".extraConfig = ''
          import ts_host
          reverse_proxy localhost:2283
        '';
        "files.schwennesen.org".extraConfig = ''
          import ts_host
          reverse_proxy localhost:3923
        '';
        "org.schwennesen.org".extraConfig = ''
          import ts_host
          reverse_proxy localhost:5000
        '';
        # TODO: enable with ./applications/opencode
        # "pollux.code.schwennesen.org".extraConfig = ''
        #   import ts_host
        #   reverse_proxy 127.0.0.1:4101
        # '';
        # "stumble.code.schwennesen.org".extraConfig = ''
        #   import ts_host
        #   reverse_proxy 127.0.0.1:4102
        # '';
      };
    };
    # Agent servers, see applications/opencode/SETUP.org
    # TODO: enable with ./applications/opencode
    # opencode-agents = {
    #   enable = true;
    #   bot = {
    #     name = "mjschwenne-bot";
    #     # TODO: replace 0 with the bot's numeric GitHub user ID (SETUP.org)
    #     email = "0+mjschwenne-bot@users.noreply.github.com";
    #   };
    #   instances = {
    #     pollux = {
    #       port = 4101;
    #       upstream = "mjschwenne/pollux";
    #       # The report is author-only (see the repo's CLAUDE.md)
    #       extraProtectedPaths = [ "latex/*" ];
    #     };
    #     stumble = {
    #       port = 4102;
    #       upstream = "splat-group/fail-chor";
    #       # No fork: the bot pushes agent/* branches, limited by rulesets (SETUP.org)
    #       fork = null;
    #       askBeforePR = true;
    #     };
    #   };
    # };
    organice = {
      enable = true;
      port = 5000;
      webdavUrl = "https://files.schwennesen.org";
    };
  };
  systemd.services.caddy.after = [ "mjs-tailscale-up.service" ];

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It's perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "23.05"; # Did you read the comment?
}
