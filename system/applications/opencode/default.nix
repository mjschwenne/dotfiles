# Always-on OpenCode servers, one per project, for dispatching work from the
# mobile app. Each instance is a sandboxed `opencode serve` running inside its
# project's own `nix develop` shell, as its own system user:
#
#   services.opencode-agents = {
#     enable = true;
#     bot = { name = "mjschwenne-bot"; email = "123+mjschwenne-bot@users.noreply.github.com"; };
#     instances.pollux = { port = 4101; upstream = "mjschwenne/pollux"; };
#   };
#
#   services.caddy.virtualHosts."pollux.code.schwennesen.org".extraConfig = ''
#     import ts_host
#     reverse_proxy 127.0.0.1:4101
#   '';
#
# Isolation, per instance:
#   - Filesystem: allowlist. /home, /root and most of /var are replaced with
#     empty tmpfs mounts, so only the instance's own state directory (which
#     holds its checkout) is visible and writable. The rest of the system is
#     read-only. Secrets reach the server only as environment variables, read
#     by systemd before the sandbox is set up; /run/secrets.d is hidden.
#   - Network: an iptables owner-match chain rejects everything the instance
#     user sends to this host, the LAN, the tailnet or other private ranges,
#     and all IPv6, except MagicDNS. Its own server port is blocked too, since
#     the agent can read the server password. The public internet stays
#     reachable over IPv4. Nix build users get the same rules, since the agent
#     can run network-enabled (fixed-output) builds through nix-daemon.
#   - Admin shell: `opencode-<name>-shell` runs in the same sandbox, because
#     the agent can plant code (git hooks, Claude Code hooks) that it runs.
#   - Config: the instance's global OpenCode config and AGENTS.md are in the
#     Nix store (XDG_CONFIG_HOME), so the agent can't rewrite its own rules.
#     Hard limits go in `policies`, which outrank the project's own config.
#   - Git: changes land as PRs opened by a bot account, and GitHub enforces
#     what the bot may push. Either the bot has read access upstream and
#     pushes to its own fork (`fork`), or (`fork = null`) it has write access
#     and repository rulesets limit it to `agent/*` branches.
#
# Model access goes through OpenCode's Claude Agent provider, which runs the
# `claude` binary with the instance's own Claude Code login in $HOME/.claude.
#
# One-time setup steps (bot account, secrets, clone, logins) are in
# SETUP.org next to this file.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.opencode-agents;
  baseDir = "/var/lib/opencode";

  instanceOpts =
    { config, ... }:
    {
      options = {
        port = lib.mkOption {
          type = lib.types.port;
          description = "Loopback port for this instance's server. Put a reverse proxy in front of it.";
        };

        upstream = lib.mkOption {
          type = lib.types.str;
          example = "splat-group/fail-chor";
          description = "GitHub owner/repo the agent fetches from and opens PRs against.";
        };

        fork = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = "${cfg.bot.name}/${lib.last (lib.splitString "/" config.upstream)}";
          defaultText = lib.literalExpression ''"''${bot.name}/<repo>"'';
          description = ''
            GitHub owner/repo of the bot's fork, which the agent pushes to; the bot
            only needs read access upstream. Set to null to push `agent/*` branches
            straight to the upstream instead. That needs write access for the bot and
            upstream rulesets that stop it from touching any other ref (SETUP.org).
          '';
        };

        baseBranch = lib.mkOption {
          type = lib.types.str;
          default = "main";
          description = "Upstream branch the agent branches from and targets with PRs.";
        };

        extraPackages = lib.mkOption {
          type = lib.types.listOf lib.types.package;
          default = [ ];
          description = "Packages on PATH in addition to the project's dev shell. Prefer adding tools to the project flake.";
        };

        protectedPaths = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [
            "flake.nix"
            "flake.lock"
            "*flake-module.nix"
            ".github/*"
            "opencode.json*"
            ".opencode/opencode.json*"
          ];
          description = ''
            Repo-relative patterns the agent's edit tools may never change (OpenCode
            policy; `*` also matches `/`). Defaults cover the flake, which defines
            the agent's own environment, CI, and the repo's OpenCode config, which
            could otherwise loosen these rules. Shell commands are not covered;
            see SETUP.org for the CI check.
          '';
        };

        extraProtectedPaths = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
          example = [ "latex/*" ];
          description = "Added to protectedPaths without replacing its defaults.";
        };

        askBeforePR = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = "Ask in the app before `gh pr create`, so PRs aren't visible to others until approved.";
        };

        extraConfig = lib.mkOption {
          type = lib.types.attrs;
          default = { };
          description = "Merged over the generated opencode.json (lib.recursiveUpdate; lists are replaced).";
        };

        memoryMax = lib.mkOption {
          type = lib.types.str;
          default = "12G";
          description = "Hard memory limit for the server and everything it runs (not nix-daemon builds).";
        };

        cpuQuota = lib.mkOption {
          type = lib.types.str;
          default = "400%";
          description = "CPU limit; 100% is one core.";
        };
      };
    };

  mkInstance =
    name: inst:
    let
      user = "opencode-${name}";
      stateDir = "${baseDir}/${name}";
      repoDir = "${stateDir}/repo";
      protectedPaths = inst.protectedPaths ++ inst.extraProtectedPaths;
      useFork = inst.fork != null;
      # Remote the agent pushes to, and the --head of its PRs.
      pushRemote = if useFork then "fork" else "origin";
      prHead = if useFork then "${cfg.bot.name}:agent/<short-topic>" else "agent/<short-topic>";
      secretPath = config.sops.secrets."opencode/${name}/env".path;

      # Tools available even if the project's dev shell doesn't provide them.
      # `nix develop` prepends the dev shell's PATH, so project versions win.
      basePackages = [
        cfg.package
        cfg.claudePackage
        cfg.leanLspMcpPackage
        pkgs.nix
        pkgs.git
        pkgs.gh
        pkgs.bashInteractive
        pkgs.coreutils
        pkgs.findutils
        pkgs.gnugrep
        pkgs.gnused
        pkgs.gawk
        pkgs.diffutils
        pkgs.ripgrep
        pkgs.less
        pkgs.which
      ]
      ++ inst.extraPackages;

      gitConfig = pkgs.writeText "opencode-${name}-gitconfig" ''
        [user]
          name = ${cfg.bot.name}
          email = ${cfg.bot.email}
        [init]
          defaultBranch = ${inst.baseBranch}
        [credential "https://github.com"]
          helper =
          helper = !${pkgs.gh}/bin/gh auth git-credential
        [push]
          autoSetupRemote = true
      '';

      # OpenCode's global config dir. It lives in the store and is selected by
      # an environment variable the agent can't change for the server process,
      # so the agent can't loosen its own rules. OpenCode reloads config files
      # live, so a writable ~/.config/opencode would allow exactly that. Child
      # processes inherit a read-only XDG_CONFIG_HOME too; tools that need a
      # writable config dir get their own variable below.
      configHome = pkgs.linkFarm "opencode-${name}-config" [
        {
          name = "opencode/opencode.json";
          path = opencodeConfig;
        }
        {
          name = "opencode/AGENTS.md";
          path = agentsMd;
        }
      ];

      environment = {
        HOME = stateDir;
        XDG_CONFIG_HOME = "${configHome}";
        GH_CONFIG_DIR = "${stateDir}/.local/state/gh";
        GIT_CONFIG_GLOBAL = "${gitConfig}";
        GH_REPO = inst.upstream; # default repo for `gh` commands
        GH_NO_UPDATE_NOTIFIER = "1";
        DISABLE_AUTOUPDATER = "1"; # Claude Code: the binary comes from nixpkgs
        # Claude Agent provider: use this claude, not one from the dev shell.
        OPENCODE_CLAUDE_PATH = "${cfg.claudePackage}/bin/claude";
        SHELL = "${pkgs.bashInteractive}/bin/bash";
      };

      # Edit-tool paths may be reported relative to the checkout or absolute,
      # so every protected pattern is denied in both forms.
      protectedEdits = lib.concatMap (p: [
        "edit:${p}"
        "edit:${repoDir}/${p}"
      ]) protectedPaths;

      opencodeConfig = pkgs.writeText "opencode-${name}.json" (
        builtins.toJSON (
          lib.recursiveUpdate {
            "$schema" = "https://opencode.ai/config.json";
            model = cfg.model;
            update = "disable"; # the binary comes from nixpkgs
            shell = "${pkgs.bashInteractive}/bin/bash";

            # Lighter work on the cheaper model; the main agent keeps cfg.model.
            agents = {
              explore.model = cfg.lightModel;
              general.model = cfg.lightModel;
            };

            # Searches run through Claude Code and count against the Claude plan.
            websearch.provider = "claude-agent";

            # stdio server: it finds the Lean project from the files it's asked
            # about, and runs `lake` from the dev shell on PATH.
            mcp.servers.lean-lsp = {
              type = "local";
              command = [ "${cfg.leanLspMcpPackage}/bin/lean-lsp-mcp" ];
            };

            skills = cfg.extraSkills;

            # Soft rules (allow / ask). OpenCode's default for `build` is allow.
            permissions = lib.optional inst.askBeforePR {
              action = "shell";
              resource = "gh pr create *";
              effect = "ask";
            };

            # Hard denies. Policies from this (global) config outrank the repo's
            # own opencode.json and saved "Allow always" approvals.
            policies =
              map
                (resource: {
                  action = "tool.use";
                  inherit resource;
                  effect = "deny";
                })
                (
                  protectedEdits
                  ++ [
                    # The bot token is for pushing agent branches and opening PRs
                    # only. These are guard rails against mistakes; GitHub's
                    # permissions and rulesets are what actually stop the bot.
                    "shell:gh pr merge *"
                    "shell:gh pr review *"
                    "shell:gh release *"
                    "shell:gh workflow *"
                    "shell:gh repo delete *"
                    "shell:gh api *"
                    "shell:gh auth *"
                  ]
                  ++ (
                    if useFork then
                      [ "shell:git push origin *" ]
                    else
                      [
                        "shell:git push * ${inst.baseBranch}"
                        "shell:git push *:${inst.baseBranch}"
                        "shell:git push *--tags*"
                      ]
                  )
                  ++ [
                    # Claude Code's login. Doesn't stop a determined shell command.
                    "read:${stateDir}/.claude/*"
                    "read:${stateDir}/.claude.json"
                    "generate_image:*"
                  ]
                );
          } inst.extraConfig
        )
      );

      agentsMd = pkgs.writeText "opencode-${name}-AGENTS.md" ''
        # Server environment

        You are running unattended on a home server. The user dispatches tasks from their
        phone and reviews your work as GitHub pull requests.

        - The project checkout is `${repoDir}`. Its flake's dev shell is already loaded
          into your environment; do not run `nix develop` or `direnv`. If you change the
          flake's dev shell, tell the user the server must be restarted to pick it up.
        - You can reach the public internet, but not services on this machine, the local
          network or the tailnet. Connection refusals to those are expected.
        - Your home directory and the checkout are the only writable locations.
        - Never modify these paths, by any means including shell commands; the user
          maintains them: ${lib.concatMapStringsSep ", " (p: "`${p}`") protectedPaths}.
          If a task needs a change there, describe the change in your reply and the PR
          body instead.

        # Git workflow

        ${
          if useFork then
            ''
              - `origin` is github.com/${inst.upstream}. You can fetch from it but cannot push.
              - `fork` is github.com/${inst.fork}. Push all work there.''
          else
            ''
              - `origin` is github.com/${inst.upstream}. You can push only branches named
                `agent/*` to it; GitHub rejects anything else, including tags and changes to
                the protected paths above.''
        }
        - Start every task from fresh upstream code:
          `git fetch origin && git switch -c agent/<short-topic> origin/${inst.baseBranch}`.
        - Never commit to or push `${inst.baseBranch}`. Never force-push a branch with an open
          PR unless the user asks.
        - Publish with `git push -u ${pushRemote} agent/<short-topic>`, then open a PR:
          `gh pr create --repo ${inst.upstream} --base ${inst.baseBranch} --head ${prHead} --title "..." --body "..."`.
          Say in the body that an agent prepared it, summarize the change and list what you
          ran to test it. Reply to the user with the PR URL.${lib.optionalString inst.askBeforePR "\n  Opening the PR asks the user for approval first; that is expected."}
      '';

      # Identity, secrets and sandbox, shared by the server and the admin shell.
      sandboxConfig = {
        User = user;
        Group = "opencode";
        # Read by systemd as root before the sandbox exists:
        # OPENCODE_PASSWORD (server login) and GH_TOKEN (bot account).
        EnvironmentFile = secretPath;
        UMask = "0077";

        # Filesystem: read-only system, allowlisted writable state.
        ProtectSystem = "strict";
        ProtectHome = "tmpfs";
        TemporaryFileSystem = [
          "/var/lib:ro"
          "/var/log:ro"
          "/var/cache:ro"
        ];
        BindPaths = [ stateDir ];
        ReadWritePaths = [ stateDir ];
        InaccessiblePaths = [
          "-/run/secrets.d"
          "-/run/postgresql"
          "-/run/docker.sock"
          "-/run/podman"
          # Tailscale's local API answers any local user (peers, addresses).
          "-/run/tailscale"
          # System bus: nothing here needs it, and it exposes system services.
          "-/run/dbus"
          "-/var/spool"
          "-/var/db"
          "-/var/backup"
          "-/var/mail"
          "-/srv"
          "-/mnt"
          "-/media"
          "-/opt"
        ];
        PrivateTmp = true;
        PrivateDevices = true;
        PrivateIPC = true;

        # Processes and kernel.
        ProtectProc = "invisible";
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        ProtectClock = true;
        ProtectHostname = true;
        NoNewPrivileges = true;
        CapabilityBoundingSet = "";
        AmbientCapabilities = "";
        RestrictSUIDSGID = true;
        RestrictNamespaces = true;
        RestrictRealtime = true;
        LockPersonality = true;
        RemoveIPC = true;
        MemoryDenyWriteExecute = false; # Bun and dev tooling JIT
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
          "AF_INET6"
          "AF_NETLINK"
        ];
        SystemCallArchitectures = "native";
        SystemCallFilter = [ "@system-service" ];
        SystemCallErrorNumber = "EPERM"; # fail calls, don't kill the process

        # Resources. Nix builds run in nix-daemon and aren't counted here.
        MemoryHigh = "75%";
        MemoryMax = inst.memoryMax;
        CPUQuota = inst.cpuQuota;
        TasksMax = 4096;
        CPUWeight = 50;
        IOWeight = 50;
      };

      # sandboxConfig as systemd-run arguments. List settings are given once
      # per item (systemd appends them); an empty string resets the setting.
      sandboxArgs = lib.concatLists (
        lib.mapAttrsToList (
          k: v:
          let
            str = x: if lib.isBool x then lib.boolToString x else toString x;
          in
          map (x: "--property=${k}=${str x}") (lib.toList v)
        ) sandboxConfig
      );

      # Admin shell as the instance user, in the same sandbox as the server,
      # with the same environment and secrets (but not the dev shell). Used
      # for the one-time clone and `claude auth login`, and for debugging.
      # It's sandboxed because the agent can write to everything it runs:
      # git hooks and config in the checkout, Claude Code's settings, etc.
      #   opencode-<name>-shell              interactive bash
      #   opencode-<name>-shell <cmd> ...    run one command
      rootShell = pkgs.writeShellScript "opencode-${name}-shell-root" ''
        set -euo pipefail
        if [ -t 0 ] && [ -t 1 ]; then io=--pty; else io=--pipe; fi
        [ $# -gt 0 ] || set -- ${pkgs.bashInteractive}/bin/bash --norc -i
        exec ${config.systemd.package}/bin/systemd-run "$io" --wait --collect --quiet \
          --description=${lib.escapeShellArg "OpenCode ${name} admin shell"} \
          ${lib.escapeShellArgs sandboxArgs} \
          --property=WorkingDirectory=${stateDir} \
          ${
            lib.escapeShellArgs (
              lib.mapAttrsToList (k: v: "--setenv=${k}=${v}") (
                environment // { PATH = lib.makeBinPath basePackages; }
              )
            )
          } \
          --setenv=TERM="''${TERM:-xterm-256color}" \
          -- "$@"
      '';
      shellCmd = pkgs.writeShellScriptBin "opencode-${name}-shell" ''
        exec /run/wrappers/bin/sudo ${rootShell} "$@"
      '';
    in
    {
      inherit
        user
        stateDir
        repoDir
        opencodeConfig
        agentsMd
        shellCmd
        ;

      service = {
        description = "OpenCode agent server for ${name}";
        wantedBy = [ "multi-user.target" ];
        wants = [ "network-online.target" ];
        # The egress rules live in the firewall; don't run without them.
        requires = [ "firewall.service" ];
        after = [
          "network-online.target"
          "firewall.service"
          "nix-daemon.socket"
          "systemd-tmpfiles-setup.service"
        ];
        # Skipped until the repo has been cloned (see SETUP.org).
        unitConfig.ConditionPathExists = "${repoDir}/flake.nix";
        restartTriggers = [
          opencodeConfig
          agentsMd
          gitConfig
        ];

        path = basePackages;
        inherit environment;

        serviceConfig = sandboxConfig // {
          WorkingDirectory = repoDir;
          ExecStart = lib.escapeShellArgs [
            "${pkgs.nix}/bin/nix"
            "develop"
            repoDir
            "--command"
            "${cfg.package}/bin/opencode"
            "serve"
            "--hostname"
            "127.0.0.1"
            "--port"
            (toString inst.port)
          ];
          Restart = "on-failure";
          RestartSec = "10s";
        };
      };

      tmpfiles = [
        "d ${stateDir} 0700 ${user} opencode -"
      ];

      # Rules for this instance's user, appended to the opencode-egress chain.
      # Not even its own port: the agent can read the server password (from
      # its environment or /proc), and with it could answer its own prompts.
      firewallRules = ''
        ip46tables -A opencode-egress -m owner --uid-owner ${user} -j opencode-agent
      '';
    };

  instances = lib.mapAttrs mkInstance cfg.instances;
in
{
  options.services.opencode-agents = {
    enable = lib.mkEnableOption "sandboxed per-project OpenCode servers";

    package = lib.mkPackageOption pkgs "opencode" { };
    claudePackage = lib.mkPackageOption pkgs "claude-code" { };

    leanLspMcpPackage = lib.mkPackageOption pkgs "lean-lsp-mcp" { };

    model = lib.mkOption {
      type = lib.types.str;
      default = "claude-agent/opus";
      description = "Default model for new sessions.";
    };

    lightModel = lib.mkOption {
      type = lib.types.str;
      default = "claude-agent/sonnet";
      description = "Model for lighter work: the explore and general subagents.";
    };

    extraSkills = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [
        # Skill-only install of lean4-skills (the Claude Code plugin's skill and
        # references; its hooks, commands and helper scripts aren't included).
        "${
          pkgs.fetchFromGitHub {
            owner = "cameronfreer";
            repo = "lean4-skills";
            rev = "3f913c66251b8712bb58e6ce83a453fa96e3f94f";
            hash = "sha256-6aPUpLW61XAvZ2+yLY9RhY1/N5zlQtBE3Em/PBANuoc=";
          }
        }/plugins/lean4/skills"
      ];
      defaultText = lib.literalExpression "[ \"\${lean4-skills}/plugins/lean4/skills\" ]";
      description = ''
        Extra skill directories for every instance. Project skills in .claude/skills,
        .agents/skills and .opencode/skills are found automatically.
      '';
    };

    bot = {
      name = lib.mkOption {
        type = lib.types.str;
        description = "GitHub account the agents commit, push and open PRs as.";
      };
      email = lib.mkOption {
        type = lib.types.str;
        description = "Commit email for the bot, normally its <id>+<name>@users.noreply.github.com address.";
      };
    };

    instances = lib.mkOption {
      type = lib.types.attrsOf (lib.types.submodule instanceOpts);
      default = { };
      description = "One OpenCode server per project.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.networking.firewall.enable && !config.networking.nftables.enable;
        message = "services.opencode-agents: the egress rules use the iptables firewall backend.";
      }
      {
        assertion =
          let
            ports = lib.mapAttrsToList (_: i: i.port) cfg.instances;
          in
          lib.length ports == lib.length (lib.unique ports);
        message = "services.opencode-agents: every instance needs its own port.";
      }
      {
        # The egress rules match Nix builds by the nixbld group.
        assertion =
          !(config.nix.settings.auto-allocate-uids or false)
          && (config.nix.settings.build-users-group or "nixbld") == "nixbld";
        message = "services.opencode-agents: Nix builds must run as nixbld users for the egress rules.";
      }
    ];

    users.groups.opencode = { };
    users.users = lib.mapAttrs' (
      _: i:
      lib.nameValuePair i.user {
        isSystemUser = true;
        group = "opencode";
        home = i.stateDir;
        createHome = false; # tmpfiles creates it with 0700
      }
    ) instances;

    # Owned by root: systemd reads it into the server's environment, the
    # agent never sees the file.
    sops.secrets = lib.mapAttrs' (
      name: _:
      lib.nameValuePair "opencode/${name}/env" {
        owner = "root";
        mode = "0400";
        restartUnits = [ "opencode-${name}.service" ];
      }
    ) cfg.instances;

    systemd.tmpfiles.rules = [
      "d ${baseDir} 0755 root root -"
    ]
    ++ lib.concatMap (i: i.tmpfiles) (lib.attrValues instances);

    systemd.services = lib.mapAttrs' (
      name: i: lib.nameValuePair "opencode-${name}" i.service
    ) instances;

    environment.systemPackages = lib.mapAttrsToList (_: i: i.shellCmd) instances;

    # Egress policy for the instance users. Everything they send goes through
    # opencode-agent unless it is a reply on an existing connection (Caddy's
    # proxied requests).
    #
    # Nix builds get the same policy, for every user's builds on this host.
    # The agent can ask nix-daemon for a fixed-output derivation, whose
    # builder runs as a nixbld user with the host's network and whose output
    # the agent reads in the build log. Without this, any agent could reach
    # this host's services, the LAN and the tailnet that way. Ordinary builds
    # have no network and are unaffected; substitution runs as root.
    networking.firewall.extraCommands = ''
      ip46tables -N opencode-egress 2>/dev/null || ip46tables -F opencode-egress
      ip46tables -N opencode-agent 2>/dev/null || ip46tables -F opencode-agent
      ip46tables -N opencode-reject 2>/dev/null || ip46tables -F opencode-reject

      ip46tables -A opencode-reject -m limit --limit 6/min -j LOG --log-prefix "opencode-blocked: " --log-uid
      ip46tables -A opencode-reject -j REJECT

      # MagicDNS, then anything on this host (any of its addresses), then
      # private, link-local, CGNAT/tailnet and multicast ranges.
      iptables  -A opencode-agent -d 100.100.100.100 -p udp --dport 53 -j RETURN
      iptables  -A opencode-agent -d 100.100.100.100 -p tcp --dport 53 -j RETURN
      ip6tables -A opencode-agent -d fd7a:115c:a1e0::53 -p udp --dport 53 -j RETURN
      ip6tables -A opencode-agent -d fd7a:115c:a1e0::53 -p tcp --dport 53 -j RETURN
      ip46tables -A opencode-agent -m addrtype --dst-type LOCAL -j opencode-reject
      for net in 0.0.0.0/8 10.0.0.0/8 100.64.0.0/10 127.0.0.0/8 169.254.0.0/16 \
                 172.16.0.0/12 192.168.0.0/16 224.0.0.0/4 240.0.0.0/4; do
        iptables -A opencode-agent -d "$net" -j opencode-reject
      done
      # No IPv6 beyond DNS: LAN devices with global IPv6 addresses can't be
      # told apart from the internet by address. GitHub is IPv4-only, and the
      # immediate reject makes dual-stack clients fall back to IPv4 at once.
      ip6tables -A opencode-agent -j opencode-reject

      ip46tables -A opencode-egress -m conntrack --ctstate ESTABLISHED,RELATED -j RETURN
      ${lib.concatMapStrings (i: i.firewallRules) (lib.attrValues instances)}
      ip46tables -A opencode-egress -m owner --gid-owner nixbld -j opencode-agent

      ip46tables -C OUTPUT -j opencode-egress 2>/dev/null || ip46tables -I OUTPUT -j opencode-egress
    '';
    networking.firewall.extraStopCommands = ''
      ip46tables -D OUTPUT -j opencode-egress 2>/dev/null || true
    '';
  };
}
