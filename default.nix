with import <nixpkgs> {};

stdenv.mkDerivation {
  name = "mini-haskell";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./Makefile ./blynn.c ./bootstrap ./classy.hs ./classy ./examples
    ];
  };
  buildFlags = [ "bootstrap" ];
  doCheck = true;
  checkPhase = "sh bootstrap/check.sh";
  installPhase = ''
    mkdir -p "$out/bin" "$out/share/mini-haskell"
    cp build/blynn "$out/bin/blynn"
    cp build/classy "$out/share/mini-haskell/classy"
  '';
}
