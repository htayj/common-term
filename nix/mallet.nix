# Mallet, a linter for Common Lisp, from its release binary.
# Use: pkgs.callPackage ./mallet.nix { }
{ lib, stdenv, fetchurl, patchelf }:
let
  # What patchelf 0.19.2 makes of this executable crashes when it starts.
  patchelf_0_15 = patchelf.overrideAttrs {
    version = "0.15.2";
    src = fetchurl {
      url = "https://github.com/NixOS/patchelf/releases/download/0.15.2/patchelf-0.15.2.tar.bz2";
      hash = "sha256-F3RfVkFZyOIo/EEtplogSLhGxLa0Igt3y/IkFuAvLXw=";
    };
    patches = [ ];
    doCheck = false;
  };
in stdenv.mkDerivation (finalAttrs: {
  pname = "mallet";
  version = "0.10.1";
  src = fetchurl {
    url = "https://github.com/fukamachi/mallet/releases/download/${finalAttrs.version}/mallet-${finalAttrs.version}-linux-x86_64.tar.gz";
    hash = "sha256-mjL9TCmTrBt/rdA1MLmAVROS48owGzthdbbAaY9pU00=";
  };
  nativeBuildInputs = [ patchelf_0_15 ];
  dontConfigure = true;
  dontBuild = true;
  installPhase = ''
    runHook preInstall
    install -Dm755 bin/mallet "$out/bin/mallet"
    install -Dm644 -t "$out/share/doc/mallet" LICENSE THIRD-PARTY-LICENSES README.md VERSION
    patchelf --set-interpreter "$(cat ${stdenv.cc}/nix-support/dynamic-linker)" \
      --set-rpath ${lib.makeLibraryPath [ stdenv.cc.libc ]} "$out/bin/mallet"
    # The file ends with the offset of the Lisp image it carries, then a magic number.
    # patchelf moves the image by the size it adds, so the offset has to follow.
    size=$(stat -c %s "$out/bin/mallet")
    added=$((size - $(stat -c %s bin/mallet)))
    offset=$(($(tail -c 16 bin/mallet | od -An -tu8 -N8) + added))
    [[ $(od -An -tx1 -j $offset -N 4 "$out/bin/mallet") == " 4c 43 42 53" ]]
    for ((byte = 0; byte < 8; byte++)); do
      printf "\\x$(printf %02x $((offset >> (8 * byte) & 255)))"
    done | dd of="$out/bin/mallet" bs=1 seek=$((size - 16)) conv=notrunc status=none
    runHook postInstall
  '';
  # Stripping would drop the image.
  dontFixup = true;
  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    export HOME="$TMPDIR"
    version=$("$out/bin/mallet" --version)
    [[ $version == *"${finalAttrs.version}"* ]]
    printf '(defpackage #:sample (:use #:cl))\n(in-package #:sample)\n(defun run (form)\n  (eval form))\n' > sample.lisp
    if "$out/bin/mallet" --format line sample.lisp > found; then
      cat found; echo "mallet missed an eval"; exit 1
    fi
    grep -F "[no-eval]" found
    runHook postInstallCheck
  '';
  meta = {
    description = "Linter for Common Lisp";
    homepage = "https://github.com/fukamachi/mallet";
    license = lib.licenses.mit;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    mainProgram = "mallet";
    platforms = [ "x86_64-linux" ];
  };
})
