self: { config, lib, pkgs, ...}:
let
  cfgs = config.services.noodleos;
in
{
  options.services.noodleos =
  let submodule = { config, ... }:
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

        s3 = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [];
          description = ''
            List of S3 buckets to serve.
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

            S3 environment:
            noodleOS accepts the following AWS credentials:
              AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_ENDPOINT_URL, AWS_DEFAULT_REGION.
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
            Backend plugins: programs noodleos starts to serve more kinds of storage,
            each adding a target type (see the README's "Backend plugins").
            Targets of their types go in configFile or extraConfigs.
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

        gdrive = {
          enable = lib.mkEnableOption "Google Drive targets (the noodleos-gdrive backend plugin)";

          package = lib.mkOption {
            type = lib.types.package;
            default = self.packages.${pkgs.system}.noodleos-gdrive;
            description = "The noodleos-gdrive package.";
          };

          targets = lib.mkOption {
            default = [];
            description = ''
              Google Drive targets. Make a credentials file with
              `noodleos-gdrive login CLIENT.json OUT` (a person's Drive), or use a
              service account key. Keep it out of the Nix store: give its path as a string.
            '';
            type = lib.types.listOf (lib.types.submodule {
              options = {
                credentials = lib.mkOption { type = lib.types.str; description = "Path to the credentials file (authorized_user or service_account)."; };
                folder = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "A folder's link or id to serve; default all of My Drive."; };
                sharedDrive = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "A shared drive's link or id to serve."; };
                subject = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "Service accounts with domain-wide delegation: the user to act as."; };
                trash = lib.mkOption { type = lib.types.bool; default = true; description = "Deleting moves files to Drive's trash, rather than deleting them for good."; };
              };
            });
          };
        };

        package = lib.mkOption {
          type = lib.types.package;
          default = self.packages.${pkgs.system}.default;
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
        # [[backend_plugin]] tables, and the Google Drive targets.
        mkBackendsToml = cfg:
          let
            escape = s: lib.replaceStrings [ "\\" "\"" ] [ "\\\\" "\\\"" ] s;
            str = s: "\"${escape s}\"";
            list = xs: "[" + lib.concatMapStringsSep ", " str xs + "]";
            plugins = cfg.backendPlugins ++ lib.optional cfg.gdrive.enable {
              type = "gdrive";
              command = [ "${cfg.gdrive.package}/bin/noodleos-gdrive" ];
              env = [];
            };
            mkPlugin = p: ''

              [[backend_plugin]]
              type    = ${str p.type}
              command = ${list p.command}
              env     = ${list p.env}
            '';
            optionalLine = k: v: lib.optionalString (v != null) "${k} = ${str v}\n";
            mkDriveTarget = t: ''

              [[target]]
              type        = "gdrive"
              credentials = ${str t.credentials}
              trash       = ${lib.boolToString t.trash}
            '' + optionalLine "folder" t.folder
               + optionalLine "shared_drive" t.sharedDrive
               + optionalLine "subject" t.subject;
          in
            pkgs.writeText "noodleos-backends.toml"
              (lib.concatMapStrings mkPlugin plugins
               + lib.optionalString cfg.gdrive.enable (lib.concatMapStrings mkDriveTarget cfg.gdrive.targets));

        mkService = name: cfg:
        let
          serviceName = "noodleos-" + name;
          port = builtins.toString cfg.port;
          backendsToml = mkBackendsToml cfg;
          configArgs =
               (if cfg.configFile != null then [ "--config=${cfg.configFile}" ] else [])
            ++ (map (f: "--config=${f}") cfg.extraConfigs)
            ++ (map (f: "--plugin-js=${f}") cfg.plugins)
            ++ (if cfg.backendPlugins != [] || cfg.gdrive.enable then [ "--config=${backendsToml}" ] else []);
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
                ++ (map (s: "--s3=${s}") cfg.s3)
                );
              };
            };
      in
      lib.mapAttrs' mkService cfgs ;
  };
}
