final: prev: {
  # orjson is now a shim requiring meteorjson, add its wheel to anki's offline cache
  # (fixed in nixpkgs master, not yet in nixos-unstable)
  anki = prev.anki.overrideAttrs (old: {
    env =
      old.env
      // {
        UV_FIND_LINKS = prev.runCommand "anki-uv-wheels" {} ''
          mkdir -p $out
          ln -vsf ${old.env.UV_FIND_LINKS}/*.whl $out
          ln -vsf ${prev.python3.pkgs.meteorjson.dist}/*.whl $out
        '';
      };
  });
  # tables' test suite fails against the current numpy; pandas-stubs only needs
  # it (and a large test stack) for tests, not at runtime
  python3 = prev.python3.override {
    packageOverrides = _: pyprev: {
      pandas-stubs = pyprev.pandas-stubs.overridePythonAttrs (_: {
        doCheck = false;
        pythonImportsCheck = [];
      });
    };
  };
  python3Packages = final.python3.pkgs;
  fteqw-latest = final.callPackage ./fteqw.nix {};
  nix-pills-info = final.callPackage ./nix-pills-info.nix {};
  # setup.py still says 0.1.0 while the tag/derivation is 0.1.1
  npm-lockfile-fix = prev.npm-lockfile-fix.overrideAttrs (old: {
    postPatch =
      (old.postPatch or "")
      + ''
        substituteInPlace setup.py --replace 'version="0.1.0"' 'version="${old.version}"'
      '';
  });
  paktool = final.callPackage ./paktool.nix {};
  qss-m = final.callPackage ./qss-m.nix {};
  sicp-info = final.callPackage ./sicp-info.nix {};
  slade = final.callPackage ./slade.nix {};
  trenchbroom-appimage = final.callPackage ./trenchbroom.nix {};
}
