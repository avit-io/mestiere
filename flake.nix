{
  description = "Mestiere: what stands between an agent and who looks at it, as a value, with its laws";

  # Sinopia is the library this is written on, and the check of the subset it is written in
  # (tools/good-parts.el). Its nixpkgs is ours: one Emacs for both.
  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, the visual language of avit-io, which writes the site. As source, without evaluating
  # its flake.
  inputs.ocra = { url = "github:avit-io/ocra"; flake = false; };
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";
  # Capitolato: it writes the laws that are claims in the design as tests, and its skill says how
  # claims are proposed. Its nixpkgs, its Sinopia and its Ocra are ours.
  inputs.capitolato = {
    url = "github:avit-io/capitolato";
    inputs.nixpkgs.follows = "sinopia/nixpkgs";
    inputs.sinopia.follows = "sinopia";
    inputs.ocra.follows = "ocra";
  };

  outputs = { self, nixpkgs, sinopia, ocra, taccuino, capitolato }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: sito/, a page a chapter, as Ocra writes a folder of Org. Nothing is evaluated.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "mestiere"; src = ./sito; };

      # The skills for who works here: ours is in .agents/skills, these are of others.
      # nix run .#skills writes them there.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = {
          inherit (sinopia.lib.skills) good-parts law-first refactoring;
          inherit (capitolato.lib.skills) capitolato;
        };
      };
    in
    {
      # For those who want Mestiere in their own Emacs: it joins the packages of every Emacs, with
      # Sinopia, so `emacs.pkgs.withPackages (epkgs: [ epkgs.mestiere ])` has the two.
      overlays.default = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          mestiere = efinal.trivialBuild {
            pname = "mestiere";
            version = "0.1.0";
            src = ./lisp;
            packageRequires = [ efinal.sinopia ];
          };
        });
      });

      # The skill for who holds a source, or writes one: the folder of a SKILL.md. Another
      # repository takes it with github:avit-io/taccuino.
      lib.skills.mestiere = ./.agents/skills/mestiere;

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.mestiere;
        # nix build .#site → https://avit-io.github.io/mestiere/
        inherit site;
        # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
        skills = skills.program;
      };

      checks.${system} = {
        inherit site;
        # The skills in the repository are those of flake.lock, and ours is well made.
        skills = skills.check;

        # make: no warning is let through, and the laws as tests.
        lisp = pkgs.runCommand "mestiere-test-lisp"
          {
            src = pkgs.lib.fileset.toSource {
              root = ./.;
              # sito: a test holds its code and that of campione/ together.
              fileset = pkgs.lib.fileset.unions [ ./Makefile ./lisp ./campione ./test ./sito ];
            };
            # ripgrep: the tools of the reader search with it.
            nativeBuildInputs = [ pkgs.emacs-nox pkgs.ripgrep ];
          } ''
          export HOME=$TMPDIR
          cp -r $src/. . && chmod -R u+w .
          make SINOPIA=${sinopia}
          touch $out
        '';

        # The laws that are claims in the design are the ones there are: who changes one side only
        # is told. To write them again: make laws.
        laws = pkgs.runCommand "mestiere-test-laws"
          { nativeBuildInputs = [ capitolato.packages.${system}.elisp ]; } ''
          export HOME=$TMPDIR
          cp ${./docs/design.org} design.org
          capitolato-elisp design.org mestiere-laws mestiere-law | diff -u ${./lisp/mestiere-laws.el} -
          touch $out
        '';

        # The package, as another flake would take it: an Emacs that has it finds it, and Sinopia
        # with it.
        package = pkgs.runCommand "mestiere-test-package"
          { nativeBuildInputs = [ (pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.mestiere ])) ]; } ''
          export HOME=$TMPDIR
          emacs --batch --eval "(progn (require 'mestiere) (require 'mestiere-contract) (princ (mestiere-can (mestiere-loop \"\"))))"
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell { packages = [ pkgs.emacs-nox pkgs.gnumake pkgs.ripgrep ]; };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}
