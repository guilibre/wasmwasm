# Score language reference

The score language is a small DSL for describing _when_ and _how_ instruments
play - rhythm, pitch, sequencing, and live parameter control. It compiles
(via `score_compiler`) to a JSON graph that the `Conductor` runtime
(`frontend/src/audio/conductor.ts`) walks at playback time, instantiating
[instrument-language](language.md) voices as it goes.

If `language.md` describes _what a sound is_, this document describes
_when it happens_.

## Declarations

A program is a sequence of declarations, `play` statements and
[settings](#settings), each ending in `;`. A declaration has one of three
kinds:

```SCORE
lead = {instrument: "Lead"; freq: 440; dur: 1};   # block ("atomic") declaration
melody = C E G;                                   # composition declaration
triad = [0, 4, 7];                                # scale declaration
```

### Block declarations

```SCORE
lead = {instrument: "Lead"; attack: 0.01};
```

A block is a set of `field: value` pairs separated by `;`. `instrument`
(optional) names an instrument compiled by `patch_compiler`; every other field
becomes a numeric parameter (`freq`, `dur`, or any custom instrument parameter)
evaluated at compile time. A declaration whose body is only a block and nothing else is
**atomic** - it represents a single event, not a sequence.

### Composition declarations

Anything that isn't a bare block or an array is a _composition expression_ -
see [Composition expressions](#composition-expressions) below.

### Scale declarations

```SCORE
major = [0, 2, 4, 5, 7, 9, 11];
```

An array of numbers, sorted and de-duplicated at compile time. Scales are
carried through to the compiled graph (as a top-level `scales` array) for use
by callback handlers - see [conductor.md](conductor.md).

A block field named `scale` may reference a scale declaration by name:

```SCORE
major = [2^(0/12), 2^(2/12), 2^(4/12), 2^(5/12), 2^(7/12), 2^(9/12), 2^(11/12)];
melody = ({degree: 0} {degree: 1} {degree: 2})@{octave: 0}@{scale: major};
```

At compile time `scale: major` resolves to the numeric index of `major`
within the compiled graph's `scales` array - it's an error to reference an
undefined scale. `degree` and `octave` are not special to the compiler; they
are ordinary numeric fields, by convention interpreted by a callback handler
together with the referenced scale to compute `freq` at playback time (see
[conductor.md](conductor.md#callback-handlers-live-control)).

### Predefined scales

Five scales are predefined, as frequency ratios (`2^(semitone/12)`) over
their semitone steps within an octave:

- `chromatic`: `0 1 2 3 4 5 6 7 8 9 10 11`
- `major`: `0 2 4 5 7 9 11`
- `minor`: `0 2 3 5 7 8 10`
- `harmonic_minor`: `0 2 3 5 7 8 11`
- `melodic_minor`: `0 2 3 5 7 9 11`

Declaring your own scale with one of these names overrides it (in place, at
the same index in the compiled `scales` array) rather than adding a
duplicate.

## Built-in notes

Twenty-one atomic constants are predefined, covering the seven natural
degrees of a major scale with sharp (`s`) and flat (`b`) variants:

```SCORE
A As Ab  B Bs Bb  C Cs Cb  D Ds Db  E Es Eb  F Fs Fb  G Gs Gb
```

Each is a block with `freq = 440 * 2^(semitone/12)`, `dur = 1`,
`degree = <semitone mod 12>`, `octave = 0`, and `scale` set to the index of
the predefined `chromatic` scale - so `scales[p['scale']](p['degree'],
p['octave'])` (see [conductor.md](conductor.md#scale-functions)) works for
built-in notes too, not just custom `{degree, octave, scale}` blocks. You may
redeclare one of these names yourself, but only with another atomic value (a
block, or a reference that resolves to one) - a redeclaration is used to
shadow a note with a different sound, not to turn it into a sequence.

`A` is 440 Hz and the other notes go up from it, so `C` is about 523 Hz.

### Rest - `r`

`r` lasts 1 beat and starts no instrument, even under
`@{instrument: "Lead"}`. It accepts `!` like any note: `C r!1/2 E`.

Transforms still apply to a rest, but a field whose expression reads a
parameter the rest does not have is skipped, so `(C r E)@{freq: freq * 2}` is
valid. `r` may be redeclared with another atomic value.

## Composition expressions

A composition expression is built out of _terms_. Multiple terms written one
after another (separated by whitespace) play **in sequence**:

```SCORE
melody = C E G C;
```

### Grouping

Parentheses group a sub-sequence into a single term, so it can be combined
with `@`, `!`, or `||`:

```SCORE
(C E G C)!1/2
```

### Precedence

From tightest to loosest:

1. Postfix operators: `'`, `,`, `!`, `@`
2. Parallel: `||`
3. Sequence: whitespace and `~`
4. Pipe: `|>`

| Written                 | Means                     |
| ----------------------- | ------------------------- |
| `C E G!1/2`             | `C E (G!1/2)`             |
| `C D \|\| E F`          | `C (D \|\| E) F`          |
| `C E G \|> reverse`     | `(C E G) \|> reverse`     |
| `C E \|> reverse G`     | `(C E \|> reverse) G`     |
| `a \|\| b \|> tempo 90` | `(a \|\| b) \|> tempo 90` |

To give one voice its own tempo, use parentheses: `a || (b |> tempo 90)`.

### Parallel - `||`

`||` plays terms **in parallel**; the branches join back together once all of
them finish:

```SCORE
play kick || (C E G);
```

### Atomic join - `@`

`@` merges parameters onto an expression. Two forms:

```SCORE
lead@C          # merge another atomic value's params (and instrument) onto lead
melody@{freq: freq * 2}   # push a per-field transform over melody
```

**`@name`** (or `@{...}` written with only literal values) merges one atomic
value's params (and instrument, if it sets one) onto another, resolved at
compile time. Both sides must be atomic - a block literal, a note, or a
variable that resolves to one:

```SCORE
lead@C          # play the "lead" voice at C's pitch/duration
(C E G C)@{instrument: "Lead"}   # apply an instrument to a whole sequence
```

**`@{field: expr; ...}`** pushes a field-by-field transform that applies to
every atomic event reached while inside the left-hand expression - which can
be any composition, not just an atomic value. Each field's expression can
reference the _current_ value of any parameter by name (e.g. `freq`), and
evaluates to a new value for that field - or to `null` to remove it:

```SCORE
melody@{freq: freq * 2}                 # play melody an octave up
melody@{freq: freq * 2; instrument: "Lead"}   # several fields at once
```

In both forms, the right-hand side's fields win where both sides (or the
current value and the new one) define the same field. `@` chains, so
`expr@{a: 1}@{b: 2}` applies both.

### `const` fields

```SCORE
melody@{const rel: 0.1}
{const rel: 0.1; vol: 0.5}
```

Prefixing a field with `const` inside any `{...}` block (a bare block
literal/declaration or the right-hand side of `@`) locks that field: no
enclosing `@{...}` transform, however deeply nested, can ever override it.
This is different from ordinary `@` chaining, where the right-hand (more
outer) side normally wins - `const` inverts that for the fields it marks.

```SCORE
note@{const rel: 0.1}@{rel: 0.9}   # rel stays 0.1 - the const wins
```

`const` also applies to `instrument`:

```SCORE
solo@{const instrument: "Lead"}@{instrument: "Bass"}   # stays "Lead"
```

Declaring the same field `const` at two different enclosing scopes for the
same note is a compile-time error.

### `!` (duration shorthand)

```SCORE
expr ! <expr>
```

Shorthand for `expr @ {dur: <expr>}`:

```SCORE
(C E G C)!1/2    # every note lasts half a beat
```

### Octave suffixes - `'` and `,`

Written directly after an atom, `'` shifts it up an octave and `,` shifts it
down. Both are sugar for two guarded atomic joins (`@{...}`): `freq` is
multiplied/divided by 2 wherever it's present, and - independently - `octave` is
incremented/decremented by 1 wherever _it's_ present. A note's `freq` and a
`{degree: ...; octave: ...}` block's `octave` respond to the same suffix, so
both styles compose the same way:

```SCORE
C E G C'                                # ...then C one octave up (freq * 2)
{degree: 0; octave: 0}'                 # octave becomes 1
```

### Legato - `~`

`~` between two terms in a sequence inserts a dedicated `legato` node into
the compiled graph, between the last real note of the term on the left and
the first note of the term on the right - it's not a param on either note.
A `~` chain shares one `legato` node per tie, all carrying the same id:

```SCORE
a ~ b ~ c   # a -> legato(id=X) -> b -> legato(id=X) -> c
```

The id is unique per `~` chain (a fresh id every time a chain starts),
letting the runtime tell separate legato groups apart - e.g. `a~b c~d` uses
two different ids. Neither `repeat` nor `reverse` clone anything (both are
resolved at playback time - see below): a `legato` node inside a repeated or
reversed body is the same graph node reused across iterations/directions,
carrying the same id every time - the runtime's per-id voice bookkeeping
handles this correctly since it's keyed by id and updated on every visit,
regardless of how many times the same node is walked through.

The runtime decides, at playback time, whether a note reuses the previous
voice: it does if the graph node it just left carried a `legato` id, or if
the next node it's about to reach is a `legato` node (transparently
skipping over any intervening passthrough/transform nodes to check). The
note affected by `~` is always the last real note of the term on its left -
for a multi-note group this is its last note, not its first (`(C E) ~ D`
only ties `E` to `D`). `~` cannot connect a term that ends in `||`,
which has no single "last note".

`~` can also tie into a self-referential loop (see below): `body ~ name`,
where `name` is the composition's own name, inserts a `legato` node right
before the loop closes, tying `body`'s last note into the loop's first note
the next time it plays - the loop restarts without retriggering:

```SCORE
melody = C D E ~ melody   # E ties into C every time the loop repeats
```

### Self-reference (loops)

A composition that refers to its own name inside its body loops forever:

```SCORE
clock = C clock;
play clock;
```

The reference jumps back to the start, keeping the transforms around it, so
`song@{count: count + 1}` counts how many times it looped. Those transforms are
discarded when the loop ends and playback leaves the composition.

### `if`

```SCORE
if <predicate> then <a> else <b> end
```

Plays `a` if the predicate is true and `b` otherwise. Both branches are
required, and playback continues after `end` when the chosen one finishes.

The predicate is an [expression](#expressions) over the parameters of the last
event played before the `if`. Combined with self-reference, it lets a loop stop:

```SCORE
verse = (C E G C)@{count: 0};
outro = (C, C,)@{count: 0}!2;
song = verse
  if count < 3 then
    song@{count: count + 1}
  else
    outro
  end;

play song;
```

`count` is a parameter of each event, not a variable. `outro` needs it too,
because it plays inside the `@{count: count + 1}` of the last repetition.

A predicate that is just a name tests whether the parameter **exists**. Write
`count != 0` to test its value.

Under `reverse`, the predicate is evaluated when playback reaches `end` going
backward, and only the chosen branch is reversed.

### Parameters

```SCORE
motif(x; d) = (x E G x')!d;
play motif(C; 1/2) motif(D E; 1/4);
```

Parameters and arguments are separated by `;`, because `C,` means "C an octave
down". In a call, `(` comes immediately after the name: `C (D E)` is a sequence.

- A parameter used in expressions takes a constant **value** (or the name of a
  scale). One used as a term takes a **composition**. It cannot be both.
- Names in an argument keep the meaning they have where the call is written.
- Inside the body, a value parameter hides an event parameter of the same name.
- A composition can call itself only with the arguments it received, which
  forms a loop. Calls inside arguments are not recursion: `f(f(C))` is valid.

```SCORE
ost(x) = x E ost(x);         # valid: loops forever
sub(d) = C!d sub(d / 2);     # error: arguments change
```

### emit

```SCORE
emit "<id>" {field: value; ...}
```

`emit` is a term (not a pipe) that broadcasts a set of constant fields (and
optionally an `instrument`) to a named **signal** - a global mailbox
identified by a string, independent of any variable or scope. It's
instantaneous: it doesn't play a note or take any time, it just publishes
the fields and immediately continues to whatever follows it in the
sequence. Unlike `@{...}`, `emit`'s field values can't reference the
current value of a parameter - they're plain constants, evaluated the same
way as a block declaration's fields.

This is the only way for two independent voices (two `play` machines, or
two `||` branches that never rejoin) to communicate at playback time - see
[`listen`](#listen) for the receiving end.

## Pipe operators

A pipe operator applies to everything written before it within the same
parentheses, branch, argument or statement. Terms written after it continue
the sequence: `C E |> reverse G` is `(C E |> reverse) G`.

### `reverse`

```SCORE
expr |> reverse
```

Reverses the playback order of `expr`. Unlike the other pipe operators,
`reverse` isn't resolved at compile time: the compiler emits a single marker
node pointing at `expr`'s (untouched) body, and the runtime conductor walks
that body backward at playback time - flipping fork/join and
transform-push/pop roles and `legato`'s polarity as it goes. `expr` may not
contain a self-reference or a `skip`.

### `repeat`

```SCORE
expr |> repeat n
```

Repeats `expr` `n` times in sequence. `n` is a compile-time constant, at
least `1`; a fractional `n` is floored (`repeat 5.31` behaves like
`repeat 5`). `expr` may not itself be an unbounded self-referential loop.

Like `reverse` and `skip`, `repeat` isn't resolved at compile time: the
compiler emits a single marker node pointing at `expr`'s untouched body (it
is compiled once, not cloned), and the runtime conductor walks through it
`n` times in sequence, looping back to the body's start each time it
reaches the body's end, before finally continuing on to whatever follows
the `repeat`. Because the body isn't duplicated, `repeat` with a large `n`
doesn't inflate the compiled graph or its JSON representation.

### `skip`

```SCORE
expr |> skip n
```

Skips the first `n` atomic events of `expr` at playback time. `n` is a
compile-time constant, at least `0` (a fractional `n` is floored, same as
`repeat`). Like `reverse`, `skip` isn't resolved at compile time: the
compiler emits a single marker node pointing at `expr`'s untouched body,
and the runtime conductor counts down `n` as it walks through the body's
notes - each of the first `n` notes is skipped entirely (no instrument is
instantiated and no parameters are set for it; it's as if it were never
there) before playback resumes normally from the `n`+1th note onward.

If `expr` forks (`||`) while `n` is still being counted down, each branch
continues counting down its own remaining `n` independently from the fork
point. If `expr` reaches an `if`, the condition is evaluated as usual and
the countdown simply continues along whichever branch is taken.

### `fit`

```SCORE
(C E G) |> fit 1     # triplet: 1/3 of a beat each
(C E!2) |> fit 1     # 1/3, then 2/3
```

`expr |> fit t` scales every duration in `expr` by the same factor, so that it
lasts `t` beats. It is equivalent to `expr@{dur: dur * k}`, with
`k = t / D(expr)` computed as an exact fraction. `t` must be constant and greater
than 0. An outer `!` still replaces every duration, undoing the `fit`.

`D`, the duration in beats, is:

| Expression               | Duration                                                 |
| ------------------------ | -------------------------------------------------------- |
| event or rest            | its `dur` after transforms inside `expr`, or 0 if absent |
| `emit`                   | 0                                                        |
| `a b`, `a ~ b`           | `D(a) + D(b)`                                            |
| `a \|\| b`               | `max(D(a), D(b))`                                        |
| `if p then a else b end` | `D(a)`, if `D(a) = D(b)`                                 |
| `a \|> reverse`          | `D(a)`; `a` cannot contain a loop or a `skip`            |
| `a \|> repeat n`         | `floor(n) * D(a)`                                        |
| `a \|> skip n`           | `D(a)` without the skipped events                        |
| `a \|> fit t`            | `t`                                                      |
| `a \|> tempo b`          | `D(a) * T / b`, where `T` is the tempo around it         |

It is a compile error if `expr`:

- contains an infinite loop;
- contains an `if` whose branches have different durations;
- contains a `dur` that is `const` or depends on `listen` or on chance;
- contains a `|> tempo` when neither the score nor an outer `|> tempo` sets the
  tempo around it;
- has a total duration of 0.

### `tempo`

```SCORE
play melody || (bass |> tempo 90);
```

`expr |> tempo n` plays `expr` at `n` beats per minute, a constant greater than 0.
The innermost one applies. A parallel composition still ends when its last
branch ends in real time.

### listen

```SCORE
expr |> listen "<id>"
```

Merges whatever fields were most recently [`emit`](#emit)ted to signal
`"<id>"` (and its `instrument`, if it set one) onto every atomic event
reached while inside `expr` - the receiving half of `emit`. Unlike `@{...}`,
what gets merged isn't known at compile time: it's whatever the _last_
`emit "<id>"` anywhere in the piece last broadcast, at the moment each note
inside `expr` plays. If nothing has ever `emit`ted to `"<id>"` yet, `listen`
has no effect - the fields it would have merged are simply absent.

```SCORE
lead = (C E G)@{instrument: "Lead"} emit "pitch" {freq: 880};
follow = D!4 |> listen "pitch";

play lead || follow;
```

Because it depends on real-time ordering between independent voices, two
runs of the same score can `listen` a different value if the timing of
`emit`/`listen` across voices changes (e.g. after editing durations). This
is by design - `emit`/`listen` is for live coupling between voices, not a
deterministic compile-time construct like `@{...}`.

## Expressions

Used for block field values, `@{...}` field values, and `if` predicates:

- Numbers: `440`, `0.5`
- `true` / `false`: sugar for `1` / `0`
- Identifiers: only valid inside an `@{...}` field value or an `if`
  predicate, where they read the current value of a parameter (e.g. `freq`).
  `dur` is always in beats
- Arrays: `[a, b, c]` (only valid in a scale declaration)
- Ternary: `cond ? then : else`. A condition that is just a name tests whether
  the parameter exists
- Binary operators: `+ - * / % ^ == != < > <= >= & |`
- `null`

Precedence (highest to lowest): `^`, unary `-`, `* / %`, `+ -`, comparisons
(`== != < > <= >=`), `&`, `|`, `?:`.

### Chance

`&` and `|` clamp their operands to the range 0 to 1 and treat them as
independent probabilities. The result is always 0 or 1:

- `a & b` is 1 with probability `a * b`
- `a | b` is 1 with probability `a + b - a * b`

With operands 0 and 1 they are ordinary logical AND and OR. `0.3 & 1` is true
30% of the time. A single number is not a draw: `if 0.3 then` is always true.

There is a new draw each time the expression is evaluated: once per event in an
`@{...}` field, and once per visit in an `if`. Where a constant is required
(block and `emit` fields, scales, value arguments, and the operands of `repeat`,
`skip`, `fit` and `tempo`), a result that needs a draw is a compile error.

## `play`

```SCORE
play <composition expression>;
```

Each `play` statement is one entry point into the compiled graph; a program
may have several.

## Settings

```SCORE
tempo 120;
seed 42;
```

`tempo n;` sets the tempo of the whole score in beats per minute and disables
the BPM control in the interface. Without it, the interface sets the tempo.

`seed n;` makes `&` and `|` draw the same results in every playback. It does not
cover `Math.random()` in callbacks or noise generated by instruments. Each `play`
and each `||` branch draws from its own stream, so one voice's draws do not
depend on the timing of another.

Each may appear once.

## Comments

Comments run from `#` to the end of the line.

## Example

```SCORE
melody = (C E G C)@{instrument: "Lead"}!1/2;
play melody;
```

## Grammar

`{ x }` means zero or more, `[ x ]` means optional.

```ebnf
program     = { statement } ;
statement   = ( declaration | play | tempo | seed ) ";" ;
play        = "play" composition ;
tempo       = "tempo" expr ;
seed        = "seed" integer ;
declaration = name [ "(" name { ";" name } ")" ] "=" body ;
body        = block | scale | composition ;
scale       = "[" [ expr { "," expr } ] "]" ;

composition = parallel { [ "~" ] parallel | "|>" pipe } ;
parallel    = postfix { "||" postfix } ;
postfix     = atom { "'" | "," | "!" expr | "@" ( block | name ) } ;
atom        = name | call | block | conditional | emit
            | "(" composition ")" ;
call        = name "(" argument { ";" argument } ")" ;
argument    = expr | composition ;
conditional = "if" expr "then" composition "else" composition "end" ;
emit        = "emit" string block ;
pipe        = "reverse" | "repeat" expr | "skip" expr | "fit" expr
            | "tempo" expr | "listen" string ;

block       = "{" [ field { ";" field } [ ";" ] ] "}" ;
field       = [ "const" ] name ":" expr ;

expr        = or [ "?" expr ":" expr ] ;
or          = and { "|" and } ;
and         = comparison { "&" comparison } ;
comparison  = sum [ ( "==" | "!=" | "<" | ">" | "<=" | ">=" ) sum ] ;
sum         = product { ( "+" | "-" ) product } ;
product     = unary { ( "*" | "/" | "%" ) unary } ;
unary       = "-" unary | power ;
power       = primary [ "^" unary ] ;
primary     = number | string | name | "true" | "false" | "null"
            | "(" expr ")" ;
```

- The final `;` of a file is optional.
- `if`, `then`, `else` and `end` are reserved.
- `tempo`, `seed` and `fit` are keywords only where the grammar expects them, so
  they remain usable as names and parameters.

## Editor

- **Errors.** Several are shown at once. Unknown names suggest a similar one.
- **Warnings**, which do not prevent playback: unused declarations, and terms
  that never play because they follow an infinite loop.
- **Completion** offers parameters inside a body, operators after `|>`, and field
  names inside blocks.
- **Hover** shows a composition's parameters and kinds, its duration in beats (or
  why it has none), and a short description of keywords and operators.

## See also

See [conductor.md](conductor.md) for how this compiles and runs, and
[score-tutorial.md](score-tutorial.md) for a guided walkthrough.
