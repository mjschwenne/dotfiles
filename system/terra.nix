{
  lib,
  config,
  pkgs,
  nixpkgs,
  ...
}:
{
  imports = [
    # Include the results of the hardware scan
    ./terra-hardware.nix
    ./common.nix
    ./graphical.nix
  ];

  boot = {
    extraModulePackages = with config.boot.kernelPackages; [ v4l2loopback ];
    kernelModules = [ "v4l2loopback" ];
    extraModprobeConfig = ''
      options v4l2loopback devices=1 video_nr=1 card_label="OBS Cam" exclusive_caps=1
    '';
  };

  security.polkit.enable = true;
  security.lsm = lib.mkForce [ ];

  sops.secrets = {
    "terra/ssh/key".owner = "mjs";
    "terra/sol/key".owner = "mjs";
    "terra/tailscale".owner = "mjs";
  };

  nixpkgs.config.allowBroken = true;
  hardware.keyboard.qmk.enable = true;
  hardware.flipperzero.enable = true;
  hardware.graphics = {
    enable = true;
    enable32Bit = true;
    extraPackages = [
      pkgs.vulkan-validation-layers
    ];
  };

  services = {
    pipewire.extraConfig.pipewire."90-gpu-output" = {
      "context.modules" = [
        {
          name = "libpipewire-module-combine-stream";
          args = {
            "combine.mode" = "sink";
            "node.name" = "combined_gpu_sink";
            "node.description" = "All GPU Sinks";
            "combine.latency-compensate" = false;
            "combine.props" = {
              "audio.position" = [
                "FL"
                "FR"
              ];
            };
            "stream.props" = { };
            "stream.rules" = [
              {
                matches = [
                  {
                    "media.class" = "Audio/Sink";
                    "node.name" = "~alsa_output.pci-0000_03_00.1.pro-output.*";
                  }
                ];
                actions = {
                  create-stream = { };
                };
              }
            ];
          };
        }
      ];
    };
    pipewire.extraConfig.pipewire."91-echo-cancel" = {
      "context.modules" = [
        {
          name = "libpipewire-module-echo-cancel";
          args = {
            "library.name" = "aec/libspa-aec-webrtc";
            "monitor.mode" = true;
            "node.latency" = "1024/48000";
            "audio.channels" = 1;
            "audio.position" = [ "MONO" ];
            "capture.props" = {
              "node.target" =
                "alsa_input.usb-Generic_Blue_Microphones_LT_2509031133389D0100BC_111000-00.analog-stereo";
              "node.passive" = true;
            };
            "source.props" = {
              "node.name" = "echo_cancel_source";
              "node.description" = "Blue Mic (echo cancelled)";
            };
            "aec.args" = {
              "webrtc.gain_control" = false;
              "webrtc.noise_suppression" = true;
              "webrtc.high_pass_filter" = true; # helps most with the bass bleed above
            };
          };
        }
      ];
    };
    tailscale.authKeyFile = config.sops.secrets."terra/tailscale".path;
  };
  # Variables needed to run sway
  environment.variables = {
    WLR_NO_HARDWARE_CURSORS = 1;
  };

  networking.hostName = "terra"; # Define your hostname.

  # Needed for nintendo pro controllers
  hardware.steam-hardware.enable = true;
  programs.steam.enable = true;

  # android stuff for supernote
  environment.systemPackages = [
    pkgs.android-tools
  ];
  users.users.mjs.extraGroups = [ "adbusers" ];
  services.udev.packages = [
    pkgs.steam-devices-udev-rules
  ];

  services = {
    xserver = {
      wacom.enable = true;
    };

    fwupd.enable = true;

    kmonad = {
      enable = false;
      keyboards = {
        kinesisFreestyleEdge = {
          device = "/dev/input/by-id/usb-Kinesis_Freestyle_Edge_RGB_Keyboard_264575131106-if01-event-kbd";
          config = builtins.readFile ./applications/kmonad/freestyle.kdb;
        };
      };
    };
  };
  programs.kdeconnect.enable = true;
  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It's perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "23.05"; # Did you read the comment?
}
