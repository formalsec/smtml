{ pkgs ? import (builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/nixos-unstable.tar.gz";
  }) {}
}:
let
  # nixpkgs still packages dolmen 0.10, but smtml requires 0.11.
  # dolmen_type/dolmen_loop/dolmen_model inherit src+version from dolmen,
  # so overriding dolmen in the scope is enough to bump all of them.
  ocamlPackages = pkgs.ocamlPackages.overrideScope (_self: super: {
    dolmen = super.dolmen.overrideAttrs (old: {
      version = "0.11";
      src = pkgs.fetchurl {
        url = "https://github.com/Gbury/dolmen/releases/download/v0.11/dolmen-0.11.tbz";
        hash = "sha256:235c78a1f4dabc6c116d3d1cf51af286cb3fbed713c6116cd5d1b1cbed0cc87f";
      };
      # dolmen 0.11 also uses uutf and dune-site (not in the 0.10 expression)
      propagatedBuildInputs = old.propagatedBuildInputs ++ [
        super.uutf
        super.dune-site
      ];
    });
    # dolmen_loop 0.11 also uses zarith (not in the 0.10 expression)
    dolmen_loop = super.dolmen_loop.overrideAttrs (old: {
      propagatedBuildInputs = old.propagatedBuildInputs ++ [
        super.zarith
      ];
    });
  });
in
pkgs.mkShell {
  dontDetectOcamlConflicts = true;
  nativeBuildInputs = with ocamlPackages; [
    dune_3
    dune-glob
    findlib
    bisect_ppx
    mdx
    menhir
    merlin
    ocaml
    ocamlformat
    ocp-browser
    odoc
    alcotest
  ];
  buildInputs = with ocamlPackages; [
    afl-persistent
    bos
    cmdliner
    cohttp-lwt-unix
    dune-build-info
    dune-site
    dolmen_model
    dolmen_type
    extunix
    fpath
    hc
    logs
    lwt
    menhirLib
    mtime
    ocaml_intrinsics
    prelude
    ppx_enumerate
    scfg
    sexplib
    tls-lwt
    yojson
    z3
    zarith
  ];
}
