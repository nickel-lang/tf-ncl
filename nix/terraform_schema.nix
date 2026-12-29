providers:
{ lib, runCommand, formats, tf, cacert, schema-merge }:
let
  cleanProviderName = builtins.replaceStrings [ "_" ] [ "-" ];

  required_providers = providers: lib.mapAttrs
    (_: p: {
      inherit (p) version;
      source =
        let
          s =
            if (lib.getName tf == "opentofu")
            then builtins.replaceStrings [ "registry.terraform.io" ] [ "registry.opentofu.org" ] p.provider-source-address
            else p.provider-source-address;
        in
        lib.toLower s;
    })
    providers;

  retrieveProviderSchema = name: provider:
    let
      cleanName = cleanProviderName name;
      mainJson = (formats.json { }).generate "main.tf.json" {
        terraform.required_providers = required_providers { "${cleanName}" = provider; };
      };

      tf-with-plugins = tf.withPlugins (_: [ provider ]);
    in
    runCommand "${name}.json" { } ''
      cp ${mainJson} main.tf.json
      ${lib.getExe tf-with-plugins} init
      ${lib.getExe tf-with-plugins} providers schema -json >$out
    '';

  ps = (builtins.listToAttrs (builtins.map
    ({ name, value }: {
      name = cleanProviderName name;
      inherit value;
    })
    (lib.attrsToList providers)));

  providersJson =
    (formats.json { }).generate "providers.json" (required_providers ps);
in
runCommand "schemas" { } ''
  mkdir schemas
  ${lib.concatStringsSep "\n" (lib.mapAttrsToList
    (name: provider: ''
      ln -s ${retrieveProviderSchema name provider} schemas/"${name}.json"
    '')
    ps)}
  ln -s ${providersJson} providers.json

  mkdir -p $out
  ln -s ${providersJson} $out/providers.json
  ${lib.getExe schema-merge} . > $out/schema.json
''
