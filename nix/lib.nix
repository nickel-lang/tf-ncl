{ pkgs, tf }:
let
  inherit (pkgs) callPackage mkShell lib;
in
rec {
  generateJsonSchema = tf: providerFn: callPackage
    (import ./terraform_schema.nix (providerFn pkgs.terraform-providers.actualProviders))
    {
      inherit tf;
      inherit (pkgs) schema-merge;
    };

  generateSchema = tf: providerFn: callPackage
    ./nickel_schema.nix
    {
      inherit (pkgs) tf-ncl;
      jsonSchema = generateJsonSchema tf providerFn;
    };

  mkDevShell =
    { providerFn, extraNickelInput ? "", packages ? [ ] }: mkShell {
      buildInputs =
        let
          devShellPackages =
            lib.attrValues (callPackage ./devshell.nix
              {
                inherit generateSchema tf;
                nickel = pkgs.nickel;
              }
              { inherit providerFn extraNickelInput; }
            );
        in
        devShellPackages ++ packages ++ [
          pkgs.nickel
          pkgs.topiary
        ];

      shellHook = ''
        cat <<EOF
          * Use 'link-schema' to produce 'tf-ncl-schema.ncl'
          * Use 'run-nickel' to evaluate 'main.ncl' to a Terraform deployment
          * Use 'run-opentofu'/'run-terraform' to first evaluate 'main.ncl' and then run Opentofu/Terraform on the result
        EOF
      '';
    };
}
