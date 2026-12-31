{
  # opam itself comes from nix; the OCaml compiler and libraries come from opam
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { nixpkgs, ... }:
    let
      system = "aarch64-darwin";
      pkgs = nixpkgs.legacyPackages.${system};
    in {
      devShells.${system}.default = pkgs.mkShell {
        # node runs the tests compiled with js_of_ocaml; rocq (with its standard library) checks the proofs
        packages = [ pkgs.nodejs pkgs.opam pkgs.pkg-config pkgs.rocqPackages.rocq-core pkgs.rocqPackages.stdlib ];
        # Keeps the opam root inside the project so ~/.opam is not touched
        shellHook = ''
          export OPAMROOT="$PWD/.opam"
        '';
      };
    };
}
