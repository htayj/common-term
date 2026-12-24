# Pin matches the installed Autolith 0.67.0 package's nixpkgs revision.
# nix build --impure --expr 'import ./scripts/deps.nix {}' --out-link .build/deps
{ system ? builtins.currentSystem, verification ? false }:
let
  source = builtins.getFlake "github:NixOS/nixpkgs/d482ef84049d9b7276b83a06e4e4d76983830097";
  pkgs = source.legacyPackages.${system};
  lisp = pkgs.sbcl.withPackages (ps: with ps; [
    alexandria babel bordeaux-threads cffi fiveam zpng cl-ppcre
  ]);
in pkgs.symlinkJoin {
  passthru = { inherit pkgs; };
  name = if verification then "lispterm-test-tools" else "lispterm-runtime";
  paths = [ lisp pkgs.terminus_font pkgs.unscii pkgs.freetype pkgs.fontconfig.bin pkgs.libxkbcommon pkgs.libglvnd pkgs.libgbm pkgs.mesa ]
    ++ pkgs.lib.optionals verification (with pkgs; [
      xorg.xorgserver xorg.xdpyinfo xorg.xkbcomp xdotool imagemagick sway-unwrapped wtype grim fastfetch vttest
      bash coreutils git util-linux procps jq dejavu_fonts
    ]);
  # Stable runtime paths consumed by scripts/sbcl, independent of store hashes.
  postBuild = ''
    test -f "$out/share/fonts/terminus/ter-u16n.otb"
    test -f "$out/lib/libxkbcommon.so.0"
    test -f "$out/lib/libfreetype.so.6"
    test -x "$out/bin/fc-match"
    test -f "$out/share/fonts/misc/unscii-16-full.pcf.gz"
    test -f "$out/lib/libEGL.so.1"
    test -f "$out/lib/libGLESv2.so.2"
    test -f "$out/lib/libgbm.so.1"
    test -f "$out/share/glvnd/egl_vendor.d/50_mesa.json"
    test -d "$out/lib/dri"
  '';
}
