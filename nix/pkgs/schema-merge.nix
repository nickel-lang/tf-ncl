{ pkgs
, version
, ...
}:

pkgs.buildGoModule {
  pname = "schema-merge";
  inherit version;

  src = ../../schema-merge;

  vendorHash = "sha256-JWHyBLu5hqO+ed2SwdmLabwbPeKAM30UirfksI3aSPc=";

  meta.mainProgram = "schema-merge";
}
