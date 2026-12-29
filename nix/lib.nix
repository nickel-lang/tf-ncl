{ packages, pkgs }:
let
  inherit (pkgs) callPackage mkShell lib;
in rec {
  generateJsonSchema = providerFn: callPackage
    (import ./terraform_schema.nix (providerFn pkgs.terraform-providers.actualProviders))
    { inherit (packages) schema-merge; };

  generateSchema = providerFn: callPackage
    ./nickel_schema.nix
    { jsonSchema = generateJsonSchema providerFn; inherit (packages) tf-ncl; };

  mkDevShell =
    { providerFn, extraNickelInput ? "", packages ? [ ], overrideDevShell ? { } }: mkShell {
      buildInputs =
        let
          devShellPackages =
            lib.attrValues ((callPackage ./devshell.nix
              {
                inherit generateSchema;
                nickel = pkgs.nickel;
              }).override overrideDevShell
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
          * Use 'run-terraform'/'run-opentofu' to first evaluate 'main.ncl' and then run Terraform/Opentofu on the result
        EOF
      '';
    };
}
