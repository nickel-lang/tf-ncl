{ lib, writeShellScriptBin, tf, generateSchema, nickel }:
{
  # A function returning an attrset mapping local names for providers to provider derivations from nixpkgs
  # It will be passed an attrset with all available providers from nixpkgs
  providerFn
, extraNickelInput ? ""
}:
let
  ncl-schema = generateSchema tf providerFn;
  tf-with-plugins = tf.withPlugins (p: lib.attrValues (providerFn p));
in
{
  terraform = tf-with-plugins;

  link-schema = writeShellScriptBin "link-schema" ''
    set -e
    ln -sf ${ncl-schema} tf-ncl-schema.ncl
  '';

  run-nickel = writeShellScriptBin "run-nickel" ''
    set -e
    link-schema
    ${lib.getExe nickel} export > main.tf.json <<EOF
      ((import "main.ncl") & {
        ${extraNickelInput}
      }).renderable_config
    EOF
  '';

  run-tf = writeShellScriptBin "run-${lib.getName tf-with-plugins}" ''
    set -e
    run-nickel
    ${lib.getExe tf-with-plugins} "$@"
  '';
}
