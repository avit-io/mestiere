---
name: mestiere
description: How to stand between an agent (Claude Code, Qwen Code, Codex, a model with tools) and who looks at it, with Mestiere in Emacs Lisp - drive a source, do its moves, or write a new source and try it with the laws there already are. Use it when code requires mestiere or calls mestiere-after, when an agent has to be added over ACP, hooks or a protocol of its own, and when a garzone waits, stops or answers in the wrong way (una fonte, le mosse, gli eventi di un garzone, un agente nuovo).
---

# Mestiere

An agent, seen from here, is a source: a value. `(mestiere-after SOURCE NEWS)` gives
`(SOURCE . MOVES)`: how it is after what happened, and what is to be done, in order. It does
nothing. Who holds it does the moves.

**Which are you doing?** *Holding a source*: a program, a buffer, a script around one. *Writing a
source*: an agent that speaks in a way that is not here yet. If the agent speaks ACP, or has hooks
in the style of Claude Code, the source is there: what is new is only how it is started, and that is
of who holds it.

What can happen, the moves and the events: https://avit-io.github.io/mestiere/02-parole.html, or
`lisp/mestiere-source.el` and `lisp/mestiere-events.el`.

## Holding a source

1. Keep the new source in the place of the old one, **before** you do the moves: doing one can make
   something else happen at once.
2. Do every move, in the order they come:
   - `(tell EVENT)`: the state is `(mestiere-state-after HOW EVENT)`. Do not work it out yourself.
   - `(send RUN WHAT)`: give WHAT to the agent. What comes back is `(came RUN WHAT)`, with that RUN:
     keep it with the process or the request, and do not read the run of the source when it comes.
     Do not look into WHAT. Of an agent that speaks ACP it is a line of text, both ways: a newline
     goes after it, and nothing of ACP or of JSON is of who holds the source.
   - `(drop)`: leave what you were waiting for, a call or a command, and kill it.
3. What fails in the world is news: `(failed RUN WHY)`. A process that ends is `(ended RUN WHY)`. If you
   swallow an error the garzone works for ever.
4. No moves means that the gesture was not taken: say so to the person. What a source takes is
   `mestiere-can`; do not ask which agent it is.
5. Never answer for the person. An `ask` waits until they say it.

`campione/guida.el` is the least there is: a process, and the moves.

## Writing a source

1. **What it has to remember**: a list, `(TAG RUN …)`, RUN the second. Data only, no function and no
   process.
2. **Four methods** on `(head TAG)`: `mestiere-tells`, `mestiere-can`, `mestiere-asked`, and
   `mestiere-after`. Declare only what is true. What it does not take gives `(list source)`.
3. **What can come**, for the laws, and then all of them:

   ```elisp
   (require 'mestiere-contract)
   (mestiere-contract "name" (the-source-before-it-begins)
                      (lambda (source n) …))   ; WHAT, the Nth that can come to SOURCE as it is
   ```

   Its questions have the ids of `mestiere-contract-id`.
4. **An example** for what is of this agent only, or too rare for the laws, with the messages the
   agent really gave: run it once and keep them.
5. Try it with the real agent, or say to the person that you could not.

What goes wrong most:

- What comes from a past run: match `(pred (equal run))`, in each `came`, `failed` and `ended`.
- The turn ends with a question open: `asked` must be empty after `done`, and the agent that waits
  for an answer is told that it will not come.
- A line said to who waits for a yes is taken for the yes.
- `begin` when a run is there already: it ends that one.

A law that says `speaks-of-too-few-cases` is about your cases: make what matters come more often. A
law is not yours to change: they are claims in `docs/design.org` of Mestiere, and a person decides
them. If one seems wrong, show the case and ask.

## Before saying it is done

Break the source on purpose, once for each thing in the list above, and see a law fail. Then put it
back. Say what no law sees.
