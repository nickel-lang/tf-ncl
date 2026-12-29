{ lib, runCommand, tf-ncl, jsonSchema }:
runCommand "schema.ncl"
{ } ''
  ${lib.getExe tf-ncl} ${jsonSchema}/providers.json ${jsonSchema}/schema.json > $out
''
