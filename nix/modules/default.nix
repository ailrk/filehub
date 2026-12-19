self: { config, lib, pkgs, ...}:
let
  cfgs = config.services.noodleos;
in
{
  options.services.noodleos =
  let
    optional = description: lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; inherit description; };

    # The options of a storage plugin that comes with noodleos: whether it's
    # used, the package it's from, the variables of `environment` it's given
    # (besides those its targets name), and its targets.
    pluginOptions = { name, package, target, targetsDescription, env ? [] }: {
      enable = lib.mkEnableOption "${name} targets (the ${package} backend plugin)";

      package = lib.mkOption {
        type = lib.types.package;
        default = self.packages.${pkgs.stdenv.hostPlatform.system}.${package};
        description = "The ${package} package.";
      };

      env = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = env;
        description = "Environment variables passed to the plugin (it sees only these, those its targets name, PATH and HOME).";
      };

      targets = lib.mkOption {
        default = [];
        description = targetsDescription;
        type = lib.types.listOf (lib.types.submodule { options = target; });
      };
    };

    submodule = { config, ... }:
    {
      options = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = ''
            Enable noodleos
          '';
        };

        fs = lib.mkOption {
          type = lib.types.listOf lib.types.path;
          default = [];
          description = ''
            List of local file system paths to serve.
          '';
        };

        port = lib.mkOption {
          type = lib.types.int;
          default = 5000;
          description = ''
            Port to serve
          '';
        };

        readonly = lib.mkOption {
          type = lib.types.bool;
          default = false;
          description = ''
            Enable read-only mode
          '';
        };

        theme = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = ''
            noodleOS theme. Possible themes: [dark, light]
          '';
        };

        environment = lib.mkOption {
          type = lib.types.nullOr (lib.types.either lib.types.str lib.types.path);
          default = null;
          description = ''
            Path to the environment variable file. This file will be used on the systemd service.
            What a backend plugin needs from it (the S3 plugin's AWS_ACCESS_KEY_ID and the rest,
            say) is named in that plugin's `env`, in the config file.
          '';
        };

        configFile = lib.mkOption {
          type = lib.types.nullOr lib.types.path;
          default = null;
          description = ''
            Path to the main toml config file.
          '';
        };

        extraConfigs = lib.mkOption {
          type = lib.types.listOf lib.types.path;
          default = [];
          description = ''
            Additional toml config files to load after configFile.
            Later files override scalar fields; list fields (targets, plugin_js, etc.) concatenate.
          '';
        };

        plugins = lib.mkOption {
          default = [];
          type = lib.types.listOf lib.types.path;
          description = ''
            JavaScript plugin files, loaded by every page (the config's plugin_js).
          '';
        };

        backendPlugins = lib.mkOption {
          default = [];
          description = ''
            Other backend plugins: programs noodleos starts to serve more kinds of storage,
            each adding a target type (see the README's "Backend plugins"). The ones that
            come with noodleos have options of their own (gdrive, s3, webdav, sftp).
            Targets of these types go in configFile or extraConfigs.
          '';
          type = lib.types.listOf (lib.types.submodule {
            options = {
              type = lib.mkOption { type = lib.types.str; description = "The [[target]] type it provides."; };
              command = lib.mkOption { type = lib.types.listOf lib.types.str; description = "The program and its arguments."; };
              env = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [];
                description = "Environment variables passed to it (it sees only these, PATH and HOME).";
              };
            };
          });
        };

        # The storage plugins that come with noodleos. Each is enabled the same
        # way: `<name>.enable`, its targets in `<name>.targets`. (Any other
        # backend plugin goes in `backendPlugins`, its targets in a config file.)
        gdrive = pluginOptions {
          name = "Google Drive";
          package = "noodleos-gdrive";
          targetsDescription = ''
            Google Drive targets. Make a credentials file with
            `noodleos-gdrive login CLIENT.json OUT` (a person's Drive), or use a
            service account key. Keep it out of the Nix store: give its path as a string.
          '';
          target = {
            credentials = lib.mkOption { type = lib.types.str; description = "Path to the credentials file (authorized_user or service_account)."; };
            folder = optional "A folder's link or id to serve; default all of My Drive.";
            sharedDrive = optional "A shared drive's link or id to serve.";
            subject = optional "Service accounts with domain-wide delegation: the user to act as.";
            trash = lib.mkOption { type = lib.types.bool; default = true; description = "Deleting moves files to Drive's trash, rather than deleting them for good."; };
          };
        };

        s3 = pluginOptions {
          name = "S3 bucket";
          package = "noodleos-s3";
          env = [ "AWS_ACCESS_KEY_ID" "AWS_SECRET_ACCESS_KEY" "AWS_SESSION_TOKEN" "AWS_ENDPOINT_URL" "AWS_REGION" "AWS_DEFAULT_REGION" ];
          targetsDescription = ''
            Buckets. The credentials (and AWS_ENDPOINT_URL, for R2, MinIO and the
            like) come from `environment`. Others' changes to a bucket are known
            at once where its events are sent somewhere: one of eventsQueue (AWS),
            cloudflareQueue (R2) or webhookTokenEnv (MinIO, Ceph); see the README.
          '';
          target = {
            bucket = lib.mkOption { type = lib.types.str; description = "The bucket's name."; };
            eventsQueue = optional "AWS: the URL of an SQS queue the bucket's events go to.";
            cloudflareQueue = optional "R2: the Cloudflare Queue the bucket's events go to, as <account id>/<queue id>.";
            cloudflareTokenEnv = optional "R2: the variable (in `environment`) with the API token for that queue; default CLOUDFLARE_API_TOKEN.";
            webhookTokenEnv = optional "MinIO, Ceph: the variable (in `environment`) with the token events sent to the target's webhook come with.";
          };
        };

        webdav = pluginOptions {
          name = "WebDAV";
          package = "noodleos-webdav";
          targetsDescription = "Folders on WebDAV servers. Passwords come from `environment`, never from here.";
          target = {
            url = lib.mkOption { type = lib.types.str; description = "The folder's address, e.g. https://cloud.example.com/remote.php/dav/files/alice."; };
            username = optional "Who to sign in as.";
            passwordEnv = optional "The variable (in `environment`) with the password; default NOODLEOS_WEBDAV_PASSWORD.";
          };
        };

        sftp = pluginOptions {
          name = "SFTP";
          package = "noodleos-sftp";
          targetsDescription = ''
            Folders on machines reached over SSH, signed in to by key (the
            service's user's keys and known hosts, or `identity`). The package
            brings its own `ssh`.
          '';
          target = {
            host = lib.mkOption { type = lib.types.str; description = "The machine, or a Host from the service user's ~/.ssh/config."; };
            user = optional "The user there; default as ssh would.";
            port = lib.mkOption { type = lib.types.nullOr lib.types.port; default = null; description = "The port; default 22."; };
            folder = optional "The folder there; default the home folder.";
            identity = optional "A private key file, besides those ssh tries anyway. Keep it out of the Nix store: give its path as a string.";
          };
        };

        package = lib.mkOption {
          type = lib.types.package;
          default = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
        };
      };
    };
  in
    lib.mkOption {
      description = "Configure noodleos instances.";
      default = {};
      type = lib.types.attrsOf (lib.types.submodule submodule);
    };


  config = lib.mkIf (lib.any (cfg: cfg.enable) (lib.attrValues cfgs)) {
    systemd.services =
      let
        # The storage plugins that come with noodleos: for each, its program,
        # and how one of its targets is written in the config (a setting that's
        # null isn't written). `named`: the variables its targets name, which
        # it must be given too.
        shipped = cfg: [
          { type = "gdrive"; program = "noodleos-gdrive"; options = cfg.gdrive;
            named = _: [];
            settings = t: { inherit (t) credentials trash folder subject; shared_drive = t.sharedDrive; };
          }
          { type = "s3"; program = "noodleos-s3"; options = cfg.s3;
            named = t: [ (if t.cloudflareQueue != null && t.cloudflareTokenEnv == null then "CLOUDFLARE_API_TOKEN" else t.cloudflareTokenEnv) t.webhookTokenEnv ];
            settings = t: { inherit (t) bucket; events_queue = t.eventsQueue; cloudflare_queue = t.cloudflareQueue;
                            cloudflare_token_env = t.cloudflareTokenEnv; webhook_token_env = t.webhookTokenEnv; };
          }
          { type = "webdav"; program = "noodleos-webdav"; options = cfg.webdav;
            named = t: [ (if t.passwordEnv == null then "NOODLEOS_WEBDAV_PASSWORD" else t.passwordEnv) ];
            settings = t: { inherit (t) url username; password_env = t.passwordEnv; };
          }
          { type = "sftp"; program = "noodleos-sftp"; options = cfg.sftp;
            named = _: [];
            settings = t: { inherit (t) host user port folder identity; };
          }
        ];

        enabled = cfg: lib.filter (p: p.options.enable) (shipped cfg);

        # [[backend_plugin]] tables, and the targets of the plugins that come with noodleos.
        mkBackendsToml = cfg:
          let
            escape = s: lib.replaceStrings [ "\\" "\"" ] [ "\\\\" "\\\"" ] s;
            str = s: "\"${escape s}\"";
            list = xs: "[" + lib.concatMapStringsSep ", " str xs + "]";
            value = v: if lib.isBool v then lib.boolToString v else if lib.isInt v then toString v else str v;
            plugins = cfg.backendPlugins ++ map (p: {
              inherit (p) type;
              command = [ "${p.options.package}/bin/${p.program}" ];
              env = lib.unique (p.options.env ++ lib.filter (v: v != null) (lib.concatMap p.named p.options.targets));
            }) (enabled cfg);
            mkPlugin = p: ''

              [[backend_plugin]]
              type    = ${str p.type}
              command = ${list p.command}
              env     = ${list p.env}
            '';
            mkTarget = p: t: ''

              [[target]]
              type = ${str p.type}
            '' + lib.concatStrings (lib.mapAttrsToList (k: v: lib.optionalString (v != null) "${k} = ${value v}\n") (p.settings t));
          in
            pkgs.writeText "noodleos-backends.toml"
              (lib.concatMapStrings mkPlugin plugins
               + lib.concatStrings (lib.concatMap (p: map (mkTarget p) p.options.targets) (enabled cfg)));

        mkService = name: cfg:
        let
          serviceName = "noodleos-" + name;
          port = builtins.toString cfg.port;
          backendsToml = mkBackendsToml cfg;
          configArgs =
               (if cfg.configFile != null then [ "--config=${cfg.configFile}" ] else [])
            ++ (map (f: "--config=${f}") cfg.extraConfigs)
            ++ (map (f: "--plugin-js=${f}") cfg.plugins)
            ++ (if cfg.backendPlugins != [] || enabled cfg != [] then [ "--config=${backendsToml}" ] else []);
        in
          lib.nameValuePair
            serviceName
            {
              wantedBy = [ "multi-user.target" ];
              after = [ "network.target" ];
              description = "Start ${serviceName}";
              path = [ pkgs.getent ];
              serviceConfig = {
                Type = "simple";
                EnvironmentFile = if cfg.environment == null then "" else cfg.environment;
                # The state file: Settings changes, sessions, share links, history.
                StateDirectory = serviceName;
                StateDirectoryMode = "0700";
                ExecStart = lib.escapeShellArgs ([
                  "${cfg.package}/bin/noodleos"
                  "--port" port
                  "--state" "/var/lib/${serviceName}/noodleos.db"
                ]
                # Unset, the theme is Settings' to choose (dark by default).
                ++ lib.optionals (cfg.theme != null) [ "--theme" cfg.theme ]
                ++ (if cfg.readonly then [ "--readonly" ] else [])
                ++ configArgs
                ++ (map (p: "--fs=${toString p}") cfg.fs)
                );
              };
            };
      in
      lib.mapAttrs' mkService cfgs ;
  };
}
