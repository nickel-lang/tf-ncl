{ lib, writeShellScriptBin, terraform, generateSchema, nickel }:
{
  # A function returning an attrset mapping local names for providers to provider derivations from nixpkgs
  # It will be passed an attrset with all available providers from nixpkgs
  providerFn
, extraNickelInput ? ""
}:
let
  ncl-schema = generateSchema providerFn;
  terraform-with-plugins = terraform.withPlugins (p: lib.attrValues (providerFn p));
in
{
  terraform = terraform-with-plugins;

  link-schema = writeShellScriptBin "link-schema" ''
    set -e
    ln -sf ${ncl-schema} tf-ncl-schema.ncl
  '';

  run-nickel = writeShellScriptBin "run-nickel" ''
    set -e
    link-schema
    ${nickel}/bin/nickel export > main.tf.json <<EOF
      ((import "main.ncl") & {
        ${extraNickelInput}
      }).renderable_config
    EOF
  '';

  run-tf = writeShellScriptBin "run-${lib.getName terraform-with-plugins}" ''
    set -e
    run-nickel
    ${lib.getExe terraform-with-plugins} "$@"
  '';
}
