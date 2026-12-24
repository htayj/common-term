{
  description = "common-term - a Common Lisp terminal with native Wayland and X11 windows";

  outputs = { self }:
    let
      system = "x86_64-linux";
      common-term = import ./nix/package.nix { inherit system; };
    in {
      packages.${system} = {
        inherit common-term;
        default = common-term;
      };
    };
}
