{ pkgs }:
let
  inherit (pkgs) callPackage mkShell lib;
in
rec {
  generateJsonSchema = providerFn: callPackage
    (import ./terraform_schema.nix (providerFn pkgs.terraform-providers.actualProviders))
    {
      inherit (pkgs) schema-merge;
    };

  generateSchema = providerFn: callPackage
    ./nickel_schema.nix
    {
      inherit (pkgs) tf-ncl;
      jsonSchema = generateJsonSchema providerFn;
    };

  mkDevShell =
    { providerFn, extraNickelInput ? "", packages ? [ ] }: mkShell {
      buildInputs =
        let
          devShellPackages =
            lib.attrValues (callPackage ./devshell.nix
              {
                inherit generateSchema;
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
          * Use 'run-terraform' to first evaluate 'main.ncl' and then run Terraform on the result
        EOF
      '';
    };
}
