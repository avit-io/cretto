{
  description = "Cretto: promises on the ports of a cartone, kept by RED, in Emacs Lisp";

  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Cartone, whose systems Cretto reads, with the same Sinopia.
  inputs.cartone.url = "github:avit-io/cartone";
  inputs.cartone.inputs.sinopia.follows = "sinopia";
  inputs.cartone.inputs.nixpkgs.follows = "sinopia/nixpkgs";
  inputs.cartone.inputs.ocra.follows = "sinopia/ocra";
  # Ocra, for the colours of the site: the one Sinopia has.
  inputs.ocra.follows = "sinopia/ocra";
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";

  outputs = { self, nixpkgs, sinopia, cartone, ocra, taccuino }:
    let
      # ponytail: x86_64-linux only, like Sinopia and Cartone; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: the book (libro/), a page a chapter, as Ocra writes a folder of Org. Nothing is
      # evaluated: the answers are in the files.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "cretto"; src = ./libro; };

      # The skills for who works here, those of Sinopia: how code is written, and how it is changed.
      # nix run .#skills writes them in .agents/skills.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = { inherit (sinopia.lib.skills) good-parts law-first refactoring; };
      };
    in
    {
      # Cretto as a package of every Emacs: (require 'cretto) and its modules.
      overlays.default = nixpkgs.lib.composeExtensions cartone.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          cretto = efinal.trivialBuild {
            pname = "cretto";
            version = "0.1.0";
            src = ./lisp;
            packageRequires = [ efinal.sinopia efinal.cartone ];
          };
        });
      });

      # The Emacs that has Cretto, for the pkgs of the caller.
      lib.emacs = pkgs:
        (pkgs.extend self.overlays.default).emacs-nox.pkgs.withPackages (epkgs: [ epkgs.cretto ]);

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.cretto;
        # nix build .#site → the book as a site (https://avit-io.github.io/cretto/)
        inherit site;
        # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
        skills = skills.program;
      };

      checks.${system} = {
        inherit site;
        # The skills in the repository are those of flake.lock.
        skills = skills.check;
        # No warning is let through; the laws as tests; the book is current.
        lisp = pkgs.runCommand "cretto-test-lisp"
          { nativeBuildInputs = [ (cartone.lib.emacs pkgs) ]; } ''
          export HOME=$TMPDIR
          cp -r ${./lisp} lisp && cp -r ${./examples} examples && cp -r ${./test} test
          cp -r ${./libro} libro && cp -r ${./tools} tools
          chmod -R u+w .
          emacs --batch -Q -L lisp -L examples --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el examples/*.el
          rm -f lisp/*.elc examples/*.elc
          emacs --batch -Q -L lisp -L examples -l test/cretto-test.el -f ert-run-tests-batch-and-exit
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell { packages = [ (cartone.lib.emacs pkgs) pkgs.gnumake ]; };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}
