# Mestiere

Il garzone development kit: ciò che sta fra un agente e chi lo guarda.

**Il sito:** <https://avit-io.github.io/mestiere/> (in `sito/`, `nix build .#site`).

Claude Code nel suo terminale, Qwen Code via ACP, un modello con quattro strumenti: tre modi di
parlare, un mestiere solo. Raccontare, ascoltare, chiedere, fermarsi.

```elisp
(mestiere-after source news)   ; → (SOURCE . MOVES)
```

Un agente, visto da qui, è una **fonte**: un valore. Dice com'è dopo ciò che succede, e che cosa c'è
da fare. A farlo è chi la usa: per questo non ha bisogno di un buffer, né di un processo, né di
[Ponteggio](https://github.com/avit-io/ponteggio).

## Provarlo

Con [Sinopia](https://github.com/avit-io/sinopia) accanto, e un agente che parla ACP:

```sh
emacs --batch -Q -L lisp -L ../sinopia/lisp -l campione/guida.el /tmp/prova "scrivi a.txt" qwen --acp
```

## Averlo

```nix
inputs.mestiere.url = "github:avit-io/mestiere";

# in outputs: ogni Emacs ha il pacchetto, e Sinopia con lui
overlays = [ mestiere.overlays.default ];
# emacs.pkgs.withPackages (epkgs: [ epkgs.mestiere ])
```

La skill per chi lo usa, o scrive una fonte nuova, si prende con
[Taccuino](https://github.com/avit-io/taccuino):

```nix
from.mestiere = mestiere.lib.skills.mestiere;
```

## Che cosa c'è

| | |
|---|---|
| `lisp/mestiere-source.el` | l'interfaccia: le novità, le mosse, i quattro metodi |
| `lisp/mestiere-events.el` | ciò che un garzone racconta, e lo stato che ne viene |
| `lisp/mestiere-acp.el`, `-hooks.el`, `-loop.el` | le tre fonti |
| `lisp/mestiere-harness.el` | prompt, strumenti e permessi di un modello |
| `lisp/mestiere-contract.el` | le leggi di ogni fonte, da provare sulla tua |
| `campione/` | chi guida un agente, e una fonte di quaranta righe |
| `docs/design.org` | il disegno, con le leggi in `claim` |

`make` prova tutto, `nix flake check` lo fa alle revisioni fissate.
