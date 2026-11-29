> **FILED — [lfe/lfe#529](https://github.com/lfe/lfe/issues/529).**
> Title: **Native Unicode support: consistent UTF-8 defaults and explicit Latin-1 compatibility**
>
> Applied labels: `epic`, `enhancement`. Created on 29 November 2026 with
> Duncan's explicit authorization; the published title, body and labels were
> read back and verified against the approved local copy at `614b60f`.
> Source references remain pinned to `develop` at
> `0aa820e93bb592a821fe0a50b1db7e8926e56b30`; the reproduction and formatter
> example were rechecked on OTP 28 immediately before filing.
>
> The Project100 GitHub plan link was verified live on the pushed `planning`
> branch at `614b60f3d092b32ff9919548a4551aed7e8f5a5b`.
> Local plan: [project-plan.md](../project-plan.md).
> The body below the separator is the exact published issue body. Filing did
> not authorize implementation, additional remote comments or a planning push.

---

## Problem statement

I've run into something on several occasions, in different projects where I'm
consuming LFE as a library: fairly general operations on stored data with
Unicode/UTF-8, as well as cases involving filenames with non-ASCII characters.
Most recently, I ran into this while working on some improvements to the LFE
rebar3 plugin. I did some digging, and can illustrate one particular pain point
with a small save/reload example. This example concerns the contents of a file.

Paste this into an **LFE REPL on macOS/Linux**. It creates and deletes a temporary
file. The snippet itself is ASCII-only, so its input encoding cannot influence
the result:

```lisp
(let* ((original (list_to_atom '(955)))
       (path (filename:join "/tmp"
               (++ "lfe-unicode-" (os:getpid) ".lfe")))
       (`#(ok ,out) (file:open path '(write exclusive #(encoding utf8)))))
  (lfe_io:print out original)
  (file:close out)
  (let ((`#(ok ,bytes) (file:read_file path))
        (`#(ok (,loaded)) (lfe_io:read_file path)))
    (io:format "Wrote: ~ts ~w~nUTF-8 bytes: ~w~nRead:  ~ts ~w~nEqual: ~p~n"
      (list (atom_to_list original) (atom_to_list original)
            (binary_to_list bytes)
            (atom_to_list loaded) (atom_to_list loaded)
            (=:= original loaded))))
  (file:delete path))
```

Output against `develop` at `0aa820e` on OTP 28:

```text
Wrote: λ [955]
UTF-8 bytes: [206,187]
Read:  Î» [206,187]
Equal: false
```

`955` is the Unicode code point for `λ`. Its correct UTF-8 encoding is the two
bytes `[206,187]`. The reader interprets those bytes as two separate Latin-1
characters, producing a different atom.

**The writer saved `λ` correctly; the default reader did not recover it.**
The expected result is the original atom and `Equal: true`.

The pathname reader opens the file with `[read]` in
[`src/lfe_io.erl:127–141`](https://github.com/lfe/lfe/blob/0aa820e93bb592a821fe0a50b1db7e8926e56b30/src/lfe_io.erl#L127-L141).
The later Unicode scanner request doesn't select UTF-8 as the file's encoding.
Opening the input explicitly as UTF-8 before passing its device to LFE is a
workaround for this read. So ordinary save/reload is possible, but the default
LFE path doesn't preserve the value written by its own printer.

The thing is, after further digging, I don't think fixing this one example would,
on its own, give us a consistent Unicode experience. A small change could fix
this reader path, but the compiler, includes, script readers and output paths
also need to agree about encoding and character data. Making that consistent
would involve several of LFE's subsystems.

My preference would be to tighten up the handling and the contracts together:
**UTF-8 by default, with explicit Latin-1 compatibility**. I'd like to use this
as an epic for discussing that direction and tracking a sequence of focused PRs.

## Holistic solution

To make Unicode handling consistent across LFE's developer-facing entry points,
it seems like we'd need five connected pieces. Here is a consolidation of my
notes, with the practical benefit of each:

1. **A clear encoding contract: know what a file means.**

   Suppose a library loads a user-maintained `messages.lfe`. Its instructions
   should be able to say, simply, “Save this file as UTF-8.” An existing Latin-1
   file should have an explicit compatibility setting. A damaged UTF-8 file
   should produce an error rather than quietly becoming different text.

   That gives library authors predictable data loading without inventing their
   own encoding detection. We'd need to agree the declaration/option interfaces,
   precedence and BOM handling, and document migration for existing files.
   We can look to the wider BEAM ecosystem for good ideas and evolving
   convention.

2. **Consistent readers: preserve the same text through different entry points.**

   A library might generate LFE source containing a customer's name, or a
   developer might move translated messages from a data file into an included
   source file. The text should retain its meaning when read as data, compiled
   as source, included from another file or loaded by a script.

   Fixing a library's data-loading path doesn't also fix the separate script
   readers. These routes should share one encoding policy, while respecting
   explicitly configured I/O devices and preserving existing reader result shapes.
   A developer could then reuse ordinary UTF-8 text across those operations
   without supplying a different workaround for each route.

3. **Consistent writers: save and exchange text without changing it.**

   This completes the save/reload example: write `λ`, read it back, obtain `λ`.
   Printing, pretty-printing, formatting and textual compiler output should agree
   about character data and honor the destination's declared encoding.

   Another small example is a format template: supplying `café` as a decoded
   character list or as a UTF-8 binary currently gives different character
   sequences because the binary format path uses `binary_to_list`. See
   [`src/lfe_io_format.erl:46–49`](https://github.com/lfe/lfe/blob/0aa820e93bb592a821fe0a50b1db7e8926e56b30/src/lfe_io_format.erl#L46-L49).
   Once the supported text representations are explicit, a library can load a
   template and format it correctly. If an explicitly requested Latin-1 output
   cannot represent the text, the failure should be clear rather than silently
   emitting some other encoding.

4. **Well-defined, explicit language behaviour: know what values we're handling.**

   For a text-processing library, `é` can be one code point in a character list
   and two bytes in a UTF-8 binary. Both are useful representations. The reader
   should return the intended code points, the encoder should produce the
   intended bytes, and an arbitrary binary should remain unchanged.

   This chiefly makes the existing representations reliable across LFE's APIs.
   I'm not proposing a new string type, automatic identifier normalization or
   grapheme-aware string operations as part of this work. Existing BEAM name
   restrictions would remain in place too.

5. **Round-trip integration tests: make those promises dependable.**

   A library author wants these examples to keep working after upgrading LFE.
   Tests should establish concrete promises: reading `café` preserves its
   characters; saving and reloading a term preserves equality; compilation and
   scripts preserve the same literals; explicit Latin-1 still works; malformed
   UTF-8 fails visibly.

   We should check actual code points and bytes through the public entry points,
   including files, includes, scripts and redirected streams. A display that
   happens to look right isn't enough. These tests belong with the changes they
   verify, so a repair to the main reader can't leave the other routes behind.

## Tentative project plan

I'd like to structure this work so that:

1. I can make regular, meaningful, self-contained and easy-to-review contributions
   that move the effort forward with each commit. I don't want this to drag on
   for years behind a long series of dependent PRs that all have to be merged at
   once. That would be a nightmare to maintain until merge time, and to review :-)
2. Each PR makes sense as a solid contribution to LFE, both now and later. A
   reviewer shouldn't need to keep this whole project in their head to understand
   why an individual change is useful.
3. The work focuses on exactly what LFE needs to support the developer experience
   above. Even a small amount of scope creep could balloon quickly in a project
   that touches this much of the language.

With that in mind, here's the current high-level breakdown:

- **Arc 01 — File I/O.** Make the public file readers default to UTF-8, provide
  explicit Latin-1 compatibility, and bring printing/formatting and encoded-device
  round trips into agreement. The first useful contribution would be the reader
  increment, including its compatibility path, tests and documentation.
- **Arc 02 — Compilation and includes.** Apply the same contract to source and
  nested includes, then preserve Unicode through compiled values, supported
  names, metadata, diagnostics and textual compiler listings.
- **Arc 03 — Scripts and interactive tools.** Bring executable scripts,
  shell-loaded files, REPL input/output and redirected streams under the same
  contract, including checks through the installed launchers.

Each arc would contain multiple PRs, each aiming to deliver a valuable, atomic
improvement to LFE on the critical path to consistent Unicode support. Later
PRs would then do the usual of building upon already merged work; (without the
circus of a pending stack of changes/PRs that all have to land together). Relevant
tests and documentation would accompany each PR.

I suspect this is a significant enough change that it would be part of an LFE 3.0
release ...

The working detail is collected in
[Project100 — Native Unicode Support](https://github.com/lfe/lfe/blob/planning/project100-native-unicode/project-plan.md).
The API details and compatibility rules are still proposals to agree before
implementation. I'm offering to do the work; I'd like to agree the direction
and how these pieces should land with you first.
