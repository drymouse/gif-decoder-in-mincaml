{
  description = "GIF Decoder in minCaml";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";
  };

  outputs = inputs: {
    devShells = builtins.mapAttrs (system: pkgs:
      let
        # OCaml とライブラリのバージョンを揃えるため、同じ ocamlPackages から取る
        ocamlPackages = pkgs.ocamlPackages;
      in {
        default = pkgs.mkShell {
          packages = [
            ocamlPackages.ocaml
            ocamlPackages.dune_3
            ocamlPackages.findlib # ocamlfind / dune のライブラリ探索
            ocamlPackages.ocaml-lsp # エディタ用 LSP
            ocamlPackages.ocamlformat
            ocamlPackages.utop
          ];
        };
      }) inputs.nixpkgs.legacyPackages;
  };
}
