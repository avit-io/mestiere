# Mestiere

What stands between an agent and who looks at it, in Emacs Lisp on top of Sinopia. What it is:
`docs/design.org`.

Before changing anything read these, whole:

- `.agents/skills/mestiere/SKILL.md`: how a source is held, and how one is written.
- `.agents/skills/law-first/SKILL.md`: the order of a change.
- `.agents/skills/good-parts/SKILL.md`: the Emacs Lisp that is written here, without macros.

If nothing has to behave in a new way, `.agents/skills/refactoring/SKILL.md`: in place of the second.
The laws that are claims in the design are decided by a person: `.agents/skills/capitolato/SKILL.md`.

- Nothing here knows who looks: no buffer, no window, no process, and no name of Ponteggio.
- Nothing here knows which agent it is: how one is started is of who starts it.
- Documents and the site are in Italian; code, its comments, commits and pull requests in English.
- `lisp/mestiere-laws.el` is written by `make laws`: do not edit it. The code in `sito/` is that of
  `campione/`, and a test holds them together.

Tests: `make test`. Compilation, without warnings: `make compile`.

The skills named in `.agents/external-skills` come from other repositories: do not edit them here.
