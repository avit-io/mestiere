---
name: capitolato
description: How to say what a program must do as claims that a person reads and a machine tries, with Capitolato - propose the laws, find the wrong programs they let through, and write code against laws that are not yours to change. Use it when a repository has a .capitolato file or blocks of capitolato in an Org design, before writing the code such claims are about, and when someone asks for a specification, a claim, or an executable spec (una specifica, un capitolato, un claim, una legge nel disegno).
---

# Capitolato

A specification is claims. A person approves them; Bottega says whether they make sense; a
translator makes tests of them, in the language of the project, that look for a case that breaks
one. Green is not a proof: no case tried broke it.

**Which are you doing?** Do not do both in one change.

- *Writing the claims.* You propose, the person decides. No code yet.
- *Writing the code.* The claims are given: see « Code against claims ».

## Writing the claims

1. **The sentence.** Say in one or two sentences, in the words of the person, what has to happen.
   If you cannot, ask: it is not time for a claim.
2. **The words.** A thing is a type, what happens is a verb, what one asks is a question.
3. **The claims**, one for each thing the sentence says.
4. **The case.** The case that matters is a condition of the claim: « if the room was taken, then… ».
   Without it the law can be green because nothing was tried.
5. **The saboteur.** Write three wrong programs that all the claims let through: one that does
   nothing, one that does too much, one that touches what is beside. Each that passes is a claim that
   is missing. Tell the person which you tried.
6. **Take away.** An operation that no law speaks of goes. A type is concrete only if a law
   calculates with it.

```racket
(claim Albergo Type)
(claim Camera Type)

(claim libera   (→ Albergo Camera Albergo))
(claim occupata (→ Albergo Camera Bool))

(claim le-altre-restano-occupate
  (Π ((albergo Albergo) (camera Camera) (altra Camera))
    (→ (¬ (≡ camera altra))
       (≡ (occupata albergo altra) true)
       (≡ (occupata (libera albergo camera) altra) true))))
```

`Π` is « for every », and binds each name with its type. In `(→ A B C)` A and B are the conditions,
and C is what holds. Most laws are that, and end with `(≡ A B)`.

That there is something is `(Σ Camera (λ (camera) …))`: « if the hotel is not full, there is a room
that is free ». Use it when the sentence says « can » or « there is »; with no `Π` before it, it is
an example. There are also `×` (and) and `Either` (or), but two claims are better than an `×`.

- **Every name has an origin**: a claim, or the `Π` or `Σ` where it is read. Names are words, not
  letters, and in a law a name is bound once.
- **A name does not promise.** `(claim vuota Scorta)` says nothing of being empty. Call it `nuova`,
  and let a law say that it is empty.
- **It does not say how the code is made.** If one can guess the code from the claims, they say too
  much. An operation is a question, not a method.
- **An operation answers one question.** « Is it there? » and « how many? » are two.
- What is compared is made of the operations, numbers, `true`, `false`, `+`, and lists: `nil`,
  `(list a b)`, `(:: a others)`, `++`, `length`. The types are `Nat`, `Bool`, those claimed, and
  `(List T)`. No syntax of your own: if a claim needs more, say so to the person, and do not drop
  what it was about.
- What is done to the world is said as what is to be done, a list of moves, and the order is that of
  the list: `(≡ (alla-partenza albergo camera) (list (chiudi-il-conto camera) (pulisci camera)))`.
  It asks the program to decide first and act later: tell the person, it is their choice. That the
  moves are then made, how long they take, and what happens at once, no claim says.

In a design in Org the claims go under their sentence, in a block `#+begin_src capitolato`.
Compare the two: if the claims say less than the sentence, tell the person what is left out.

Check them, before there is any code: `nix run github:avit-io/capitolato -- FILE`.

## Code against claims

- **The claims are not yours to change**, nor are the generated tests. If a law seems wrong, stop,
  show the case, and ask. Do not make it weaker so that it passes.
- What you write is the code, and the file that binds the words of the claims to it: what each
  operation means here, and where the cases come from. It is short, and it computes nothing of its
  own: a person has to see at once that `occupata` means taken.
- What a law says that there is, you give: a function from what the law has already, that is named
  after the law. The test does not look for it, it tries what you give. If the law fails, either the
  program or this function is wrong: find out which before changing one.
- The cases come from the model as it is. If a test says that a condition hardly ever holds, make
  better cases, not another condition.
- A counterexample is a scenario no one had thought of. Say it to the person as one: given, when,
  then.
- When the claims change, the tests are written again by the translator, never by hand.

## Before saying it is done

Break the code on purpose, once for each claim, and see that claim fail. Then put the code back. Say
which claims there are, which wrong programs you tried, and what no claim says.
