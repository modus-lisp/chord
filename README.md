# chord

Text to speech in pure Common Lisp. No FFI, no C, no foreign libraries — the
neural network runs in Lisp, and so does everything in front of it.

chord takes English text and produces a 22.05 kHz waveform. In between it runs a
[Piper](https://github.com/rhasspy/piper) VITS voice, which is an ONNX graph of
2755 nodes and 15.65M parameters.

    (asdf:load-system :chord)
    (let ((v (chord:load-voice "export/en_US-ljspeech-medium.graph")))
      (chord:say v (first (chord:text-to-ipa "Hello, world."))
                 "hello.wav"))

MIT licensed, including the front end — see [NOTICE](NOTICE) for why that took
some doing.

## State

**Text → IPA → audio, both halves measured.**

*The engine.* The graph is run by [mill](https://github.com/modus-lisp/mill),
which chord is one consumer of — all 50 ONNX op types this voice uses are
implemented there, and everything about how fast they are is documented there.
All 2761 comparable intermediate values match onnxruntime within
`1e-4 + 1e-4*|ref|`. The three that cannot be compared are the two Gaussian draws
and the one multiply between a draw and its noise-scale gate; the gate names them
rather than skipping them quietly. The finished waveform differs from
onnxruntime's by at most 5.3e-5 — below the 3.05e-5 step of the 16-bit WAV it
gets written to.

It started at 0.05x realtime and now runs **faster than realtime on a single
core**: warm, on a busy 116-core box, the median of 15 sentences is 2.70x on one
thread, 6.57x on the default 16 and 6.91x on 64 (`CHORD_THREADS` sets it).
`inspect/profile.lisp` reports lower, because it times one cold run including the
first lexicon lookup. Convolution is over half of that, and mill vectorizes it
through a seven-operation vocabulary that a NEON port can implement in one file —
which is what makes the Raspberry Pi this is ultimately aimed at reachable.

Two gates here are about the voice rather than the arithmetic.
`inspect/node-gate.lisp` is the per-node comparison against onnxruntime, and it
is the reason any of the optimization in mill could be attempted at all: it runs
this graph against a golden value for every one of its 2755 nodes, so a wrong
answer names the node that first diverged. `inspect/pool-gate.lisp` covers the
one thing the node gate cannot see: the interpreter recycles a value's data
vector once its last reader has run, which the node gate never exercises because
it keeps every value alive. It synthesizes with the recycling off and on and
compares the waveforms bit for bit.

*The front end.* English in, IPA out, in four stages: normalize the text, look
the word up in [CMUdict](https://github.com/cmusphinx/cmudict), fall back to
rules learned from CMUdict, then map ARPAbet to the IPA the voice was trained on.
CMUdict answers about 94% of the words in ordinary prose directly; the learned
rules get **86.6% of phones and 53.7% of whole words** exactly right on a
held-out slice of the dictionary, and of the words they miss, half miss by a
single phone.

What that costs you is diction, not intelligibility. Words are rendered one at a
time, so there is no cross-word context — no linking r in `far away`. Homographs
always take the dictionary's first listing, so half of every `read`, `live` and
`record` is wrong and nothing here can notice; fixing that needs a
part-of-speech tag, which is a different problem.

## Layout

    src/text.lisp       text -> clauses of sayable words (numbers spelled out,
                        abbreviations expanded, punctuation turned into breaks)
    src/lexicon.lisp    word -> ARPAbet, by dictionary then morphology
    src/lts.lisp        word -> ARPAbet when the dictionary has never heard of it
    src/lts-data.lisp   the learned tables (generated; do not edit)
    src/arpabet.lisp    ARPAbet -> the IPA the voice was trained on
    src/g2p.lisp        the four stages, in order

    src/speech.lisp     phoneme ids, the three scale knobs, WAV output

    data/cmudict.dict   the CMU Pronouncing Dictionary (BSD)

    tools/learn-lts.lisp    CMUdict -> src/lts-data.lisp (EM alignment, ~2 min)
    tools/make-feeds.py     the three inputs a VITS voice wants, as an .npz

    inspect/text-gate.lisp  the normalizer, by table and by invariant
    inspect/lts-gate.lisp   the learned rules, on the held-out slice only
    inspect/g2p-gate.lisp   text to IPA, end to end
    inspect/node-gate.lisp  every node against onnxruntime, in order
    inspect/pool-gate.lisp  recycled data vectors change no sample
    inspect/profile.lisp    where a synthesis spends its time
    inspect/gates.lisp      the gates bin/test runs

    bin/test                the offline gates

The tensors, the graph interpreter and the ops are mill's. So are the two Python
tools that turn a `.onnx` into something either of them can read — they run once
per model, at build time, on a workstation, never on the Pi. What ships is a text
graph a person can read and a blob of little-endian floats.

## The voice

chord ships no weights — the best-sounding Piper voices are trained on corpora that forbid
redistribution — so it fetches one on first use, in Lisp:

    (asdf:load-system :chord/fetch)
    (chord:available-voices)                       ; what exists, and what each licence permits
    (let ((v (chord:ensure-voice)))                ; fetches if absent, then loads
      (chord:say v (first (chord:text-to-ipa "Hello, world.")) "hello.wav"))

`ensure-voice` downloads over weft's pure-CL TLS and mill reads the `.onnx` **directly**, so there
is no conversion step and nothing to install: no curl, no Python, no protobuf library. That matters
because the machine doing this may be modus, where there is nothing underneath the Lisp to shell
out to. `tools/export-onnx.py` still exists and still produces a smaller, faster-loading `.graph`,
but it is now an optimization rather than a dependency, and `load-voice` takes either.

The default is `en_US-lessac-medium`, because it is the best-sounding voice Piper publishes and
this is a speech engine rather than a licence. **Its data is research-only and cannot be
redistributed** — a constraint on shipping it, not on running it. `fetch-voice` says so when it
fetches. Set `chord:*default-voice*` or `$CHORD_VOICE` to `en_US-ljspeech-medium` for a
public-domain voice if what you make has to travel.

### Check the dataset licence, not the model licence

The two are routinely different, and it is the dataset that binds. Piper's card for
`en_US-lessac-medium` reads `License: mit` — which covers Piper's repository, not the speech. It
links to the Blizzard 2013 Lessac licence, which grants use *for research purposes only*, forbids
redistribution ("lend, hire, sell, distribute or otherwise part with the Materials"), and excludes
"the development, marketing, commercialisation, sale or licencing of voice synthesis ... products".
Weights trained on that data are a derived work of it.

`chord:available-voices` prints the licence of the training data for every voice it knows, which is
the fact that is hard to find and easy to get wrong. Of the English Piper voices, `ljspeech`,
`kristin`, `norman` and `cori` are public domain, `joe` and `mike` are CC0, `libritts` and `alba`
are CC BY 4.0 — and `ryan`, `hfc_*` and `lessac` cannot be shipped at all.

A multi-speaker voice (`libritts` carries 904) takes `:speaker N`:

    (chord:say v ipa "out.wav" :speaker 96)

What IS in this repo is `data/cmudict.dict` (the CMU Pronouncing Dictionary, BSD) and
`src/lts-data.lisp`, the letter-to-sound rules learned from it — both freely redistributable, which
is why they ship.

## Running the gates

    bin/test        ; the first three below, in one image; a few seconds

`bin/test` is a Lisp file that runs on `$LISP` (default `sbcl`), and finds mill in a
checkout beside this one; in an image, `(asdf:test-system "chord")`.  Each gate is
also a script of its own:

    $LISP --non-interactive --load inspect/text-gate.lisp   ; 154 pass, 8 known wrong
    $LISP --non-interactive --load inspect/lts-gate.lisp    ; 17 pass
    $LISP --non-interactive --load inspect/g2p-gate.lisp    ; 31 pass (30 without a voice)
    $LISP --dynamic-space-size 8192 --load inspect/pool-gate.lisp
    $LISP --dynamic-space-size 8192 --load inspect/node-gate.lisp

The first three need only what is in the repo (g2p-gate's voice-inventory check runs
when `$GLASS_VOICE` names a voice, and is skipped otherwise). The last two need an exported
voice, and the node gate also needs onnxruntime fixtures — both of which are
made with mill's tools, since neither is about speech:

    python3 ../mill/tools/export-onnx.py en_US-ljspeech-medium.onnx export/
    python3 tools/make-feeds.py en_US-ljspeech-medium.onnx feeds.npz
    python3 ../mill/tools/dump-fixtures.py en_US-ljspeech-medium.onnx feeds.npz fixtures/

The gates that cover the arithmetic itself — Conv and ConvTranspose against the
definition, and the strided copy behind Slice and Transpose — are in mill, and
need nothing but that repository.

## Why a graph interpreter

The alternative was to reimplement VITS from the paper. That would have been
smaller and faster, and it would have had exactly one test: does the audio sound
right. An arithmetic mistake in the middle of a 2755-node graph does not sound
wrong, it sounds slightly off, and there is no way to bisect it.

Running the graph as exported means every node has a reference answer. When
something is wrong, the gate names the node. That argument is the whole reason
mill exists as a separate thing, and it is made at more length there.

## Why no reference for the front end

There is no equivalent oracle for text-to-IPA, and pretending otherwise would
have meant copying one. The dictionary is the authority for the words it lists;
held-out entries from that same dictionary are the authority for the rules; and
for how it actually sounds, the authority is a person listening. Each gate says
which of those it is using, and the eight cases the normalizer gets wrong are in
the gate by name, with the reason.
