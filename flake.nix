{
  description = "common-term - a Common Lisp terminal with native Wayland and X11 windows";

  outputs = { self }:
    let
      system = "x86_64-linux";
      common-term = import ./nix/package.nix { inherit system; };
      inherit (import ./scripts/deps.nix { inherit system; }) pkgs;
    in {
      packages.${system} = {
        inherit common-term;
        mallet = pkgs.callPackage ./nix/mallet.nix { };
        default = common-term;
      };
    };
}
