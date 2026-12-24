{ system }:
let
  deps = import ../scripts/deps.nix { inherit system; };
  inherit (deps) pkgs;
in pkgs.stdenvNoCC.mkDerivation {
  pname = "common-term";
  version = "0-unstable";
  src = pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [
      ../common-term.asd ../lispterm.asd ../src ../engine ../vendor ../scripts ../bin
      ../terminfo ../desktop ../LICENSE ../THIRD_PARTY.org
    ];
  };
  nativeBuildInputs = [ pkgs.ncurses ];
  postPatch = "patchShebangs bin scripts";
  installPhase = ''
    runHook preInstall
    export HOME="$TMPDIR"
    COMTERM_RUNTIME=${deps} scripts/install --prefix "$out"
    patchShebangs "$out/bin"
    runHook postInstall
  '';
  # Stripping or rewriting the image would break it.
  dontFixup = true;
  meta = {
    description = "Linux Common Lisp terminal with native Wayland and X11 windows";
    homepage = "https://github.com/htayj/common-term";
    license = pkgs.lib.licenses.mit;
    mainProgram = "common-term";
    platforms = [ "x86_64-linux" ];
  };
}
