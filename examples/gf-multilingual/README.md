# FraCaS 049 in nine languages

A small check that the pipeline runs from sentences of several languages:
sentence, GF parse, abstract syntax tree, `gfToDts`, type check, proof search.
It is a smoke test of the pipeline, not an evaluation: the grammar has four
content words and three sentences.

## Contents

- `grammar/Demo.gf`: an abstract syntax that takes a fragment of the RGL
  `Grammar` and adds four words (`swede_N`, `scandinavian_N`, `nobel_prize_N`,
  `win_V2`).
- `grammar/Demo{Eng,Swe,Ger,Dut,Fre,Spa,Fin,Jpn,Chi}.gf`: the concrete
  syntaxes. Each adds only the four words to the RGL grammar of the language.
- `sentences.txt`: the two premises and the hypothesis of FraCaS 049 in each
  language. Chinese is written with a space between characters, and Japanese
  with a space between phrases, since the grammars expect tokenized input.
- `run.py`: compiles the grammar, parses every sentence, and runs
  `lightblue gf` on every combination of the trees.
- `results/`: the output of `run.py`. `summary.md` lists the verdicts.
  `<Lang>.txt` holds the trees, the semantic representations and the proof
  diagrams of the combination with the fewest definite noun phrases, and
  `<Lang>-definite.txt` those of the combination with the most. The `.html`
  files hold the same results with the diagrams drawn in MathML; open them in
  a browser.

## How to run

GF 3.12 and a compiled RGL are needed, as well as `fracas.xml`.

```bash
stack build
export LIGHTBLUE=<root of this repository>/
export GF_RGL=<gf-rgl>/dist/alltenses
export FRACAS_XML=<path of fracas.xml>
python3 examples/gf-multilingual/run.py
```

`Demo.pgf` and the intermediate files go to `build/`, which is not tracked.

## Step-by-step demo

`demo.py` runs one language and prints each step: the trees, the semantic
representations, the type check, the proof search and the verdict. It then
opens the proof diagram in a browser.

```bash
python3 examples/gf-multilingual/demo.py Fin
```

The three sentences are read from the terminal; an empty line takes the
sentence of `sentences.txt`. A capital first letter and a final period are
accepted. Of the trees of a sentence, the one with the fewest definite noun
phrases is used. `--pause` sets the wait between the steps, and `--no-open`
skips the browser.

## Results

Every language gives the verdict Yes, which is the gold answer.

- English, Swedish, German, Dutch, French and Spanish give one tree for each
  sentence, and it is the same tree in all six. The output files of these
  languages are identical.
- Finnish and Japanese have no articles, so each of the premise 1 and the
  hypothesis gets four trees (definite or indefinite, for the subject and for
  the object). All 16 combinations give Yes. A definite noun phrase in the
  premise is accommodated globally; one in the hypothesis is resolved by the
  premise.
- Chinese gives two trees for the premise 2, which differ in tense only.
