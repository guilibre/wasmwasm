# Score tutorial

This is a step-by-step introduction to the [score language](score-language.md).
It assumes you already have at least one instrument (see
[tutorial.md](tutorial.md)) compiled and available by name - we'll call it
`"Lead"` below.

## 1. Play a single note

```SCORE
play C;
```

`C` is one of the [built-in note constants](score-language.md#built-in-notes),
an atomic value with a `freq` and a `dur`, but no instrument. Nothing will
actually sound yet, because no instrument is attached.

## 2. Attach an instrument

```SCORE
play C@{instrument: "Lead"};
```

`@` merges the block's fields (here, just `instrument`) onto `C`. Now the
event carries both a pitch and a voice to play it with.

## 3. Play a sequence

Terms written one after another play in order:

```SCORE
play (C E G C)@{instrument: "Lead"};
```

Parentheses group `C E G C` into a single term so `@` applies to the whole
sequence, not just the first note.

## 4. Give it a name

Pull the melody out into its own declaration so it can be reused and
transformed:

```SCORE
melody = (C E G C)@{instrument: "Lead"};
play melody;
```

## 5. Adjust timing

`!` sets the duration of every note, in beats:

```SCORE
melody = (C E G C)@{instrument: "Lead"}!1/2;
play melody;
```

Every note in `melody` now lasts half a beat. To set the length of a whole
group instead, use `fit`: `(C E G) |> fit 1` is a triplet in one beat. `r` is a
rest, and takes `!` like a note.

## 6. Add a second voice in parallel

`||` forks playback - branches run at the same time and rejoin when both
finish:

```SCORE
bass = {instrument: "Lead"; freq: 110; dur: 2};
melody = (C E G C)@{instrument: "Lead"}!1/2;

play melody || bass;
```

## 7. Transform pitch dynamically

`@{field: expr; ...}` rewrites parameters for everything inside it, and each
field's expression can reference that parameter's current value:

```SCORE
melody = (C E G C)@{instrument: "Lead"}!1/2;
play melody@{freq: freq * 2};
```

This plays the same melody an octave up (equivalent to appending `'` to each
note, but expressed as an explicit transform).

Prefixing a field with `const` locks it against any transform wrapped around
it later:

```SCORE
solo = (C E G)@{const rel: 0.1};
play solo@{rel: 0.9};   # rel stays 0.1 - the const wins
```

## 8. Loop it

A composition that refers to itself keeps playing forever:

```SCORE
clock = (C E G C)@{instrument: "Lead"}!1/2 clock;
play clock;
```

## 9. Conditional loops with `if`

`if <predicate> then <a> else <b> end` chooses between two compositions,
according to the parameters of the last note played before it. Combined with
self-reference (step 8), it lets a loop stop:

```SCORE
verse = (C E G C)@{instrument: "Lead"; count: 0}!1/2;
outro = (C, C,)@{instrument: "Lead"; count: 0}!2;
song = verse
  if count < 3 then
    song@{count: count + 1}
  else
    outro
  end;

play song;
```

`song` plays `verse`, then either loops back into itself (bumping `count`) or
falls through to `outro`, depending on whether `count` is still under 3.

## 10. Reuse with parameters

A composition can take parameters, separated by `;`:

```SCORE
motif(x; d) = (x E G x')@{instrument: "Lead"}!d;
play motif(C; 1/2) motif(D; 1/4);
```

`x` is played, so it takes a composition; `d` is used in an expression, so it
takes a value.

## 11. Live control from JS

Everything so far is fixed at compile time. To react to what's currently
playing - e.g. add drift, follow a live scale, or read UI state - author an
`InstrumentCallbackHandler` or `GlobalCallbackHandler` in the conductor
callback editor. See [conductor.md](conductor.md#callback-handlers-live-control)
for the interface and how it's wired into playback.
