{
  description = "Cartulary ontology and expert-system agent memory";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504";

  outputs = { self, nixpkgs, ... }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      lisp = pkgs.sbcl.withPackages (ps: with ps; [
        lisa
        postmodern
        hunchentoot
        dexador
        jzon
        closer-mop
        fiveam
        bordeaux-threads
        uuid
        cl-ppcre
        alexandria
      ]);
      postgres = pkgs.postgresql_18.withPackages (extensions: [ extensions.pgvector ]);
      embeddings = pkgs.python3.withPackages (ps: [ ps.fastembed ]);
      tools = [
        lisp
        postgres
        pkgs.oxigraph
        (pkgs.lib.getBin pkgs.curl)
        (pkgs.lib.getBin pkgs.jq)
        pkgs.cacert
        pkgs.util-linux
      ];
    in {
      packages.${system} = rec {
        image = import ./deploy/nix/image.nix {
          inherit pkgs;
          revision = self.rev or self.dirtyRev or "unknown";
        };
        default = image;
      };
      devShells.${system} = {
        default = pkgs.mkShell { packages = tools; };
        embeddings = pkgs.mkShell { packages = tools ++ [ embeddings ]; };
      };
    };
}
