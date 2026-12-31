#!/usr/bin/env python3
"""Parse FraCaS 049 in nine languages with GF and run the inference on every tree.

Environment:
  GF_RGL      directory of the compiled RGL (the one that holds GrammarEng.gfo)
  FRACAS_XML  path of fracas.xml (the gold answers)
  LIGHTBLUE   root of this repository (as for lightblue itself)
"""
import itertools
import os
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
BUILD = os.path.join(HERE, "build")
RESULTS = os.path.join(HERE, "results")
LANGS = ["Eng", "Swe", "Ger", "Dut", "Fre", "Spa", "Fin", "Jpn", "Chi"]
NAMES = {"Eng": "English", "Swe": "Swedish", "Ger": "German", "Dut": "Dutch", "Fre": "French",
         "Spa": "Spanish", "Fin": "Finnish", "Jpn": "Japanese", "Chi": "Chinese"}
LABELS = ["s_049_1_p", "s_049_2_p", "s_049_4_h"]
OPTIONS = ["--problem", "49", "--maxdepth", "7", "--maxtime", "60"]


def need(var):
    value = os.environ.get(var)
    if not value:
        sys.exit("Set the environment variable " + var)
    return value


def build_grammar(rgl):
    os.makedirs(os.path.join(BUILD, "gfo"), exist_ok=True)
    files = [os.path.join(HERE, "grammar", "Demo%s.gf" % l) for l in LANGS]
    subprocess.run(["gf", "--batch", "--quiet", "--path=" + rgl, "--gfo-dir=" + os.path.join(BUILD, "gfo"),
                    "--output-dir=" + BUILD, "-make", "-name=Demo"] + files, check=True)
    return os.path.join(BUILD, "Demo.pgf")


def parse(pgf, lang, sentence):
    out = subprocess.run(["gf", "--run", pgf], input='p -lang=Demo%s "%s"\n' % (lang, sentence),
                         capture_output=True, text=True, check=True).stdout
    return [l.strip() for l in out.splitlines() if l.strip().startswith("Sentence")]


def infer(trees, cache, answers):
    if trees not in cache:
        bank = os.path.join(BUILD, "bank_%d.gf" % len(cache))
        with open(bank, "w", encoding="utf-8") as f:
            for label, tree in zip(LABELS, trees):
                f.write("lin %s = (%s);\n" % (label, tree))
        command = ["stack", "exec", "lightblue", "--", "gf", "--treebank", bank, "--answers", answers] + OPTIONS
        out = subprocess.run(command, capture_output=True, text=True, check=True).stdout
        out = re.sub(r"(?m)^(treebank|answers): .*$", r"\1: (omitted)", out)
        page = bank[:-len(".gf")] + ".html"
        subprocess.run(command + ["-s", "html", "-o", page], capture_output=True, check=True)
        with open(page, encoding="utf-8") as f:
            html = f.read().replace(bank, "(omitted)").replace(answers, "(omitted)")
        cache[trees] = (out, html)
    return cache[trees]


def field(out, name):
    m = re.search(r"(?m)^%s: (.*)$" % name, out)
    return m.group(1) if m else "?"


def main():
    rgl, answers = need("GF_RGL"), need("FRACAS_XML")
    need("LIGHTBLUE")
    pgf = build_grammar(rgl)
    sentences = {l: [] for l in LANGS}
    with open(os.path.join(HERE, "sentences.txt"), encoding="utf-8") as f:
        for line in f:
            if line.strip():
                lang, sentence = line.rstrip("\n").split(": ", 1)
                sentences[lang[len("Demo"):]].append(sentence)
    os.makedirs(RESULTS, exist_ok=True)
    cache = {}
    rows, details = [], []
    for lang in LANGS:
        parses = [parse(pgf, lang, s) for s in sentences[lang]]
        combos = sorted(itertools.product(*parses), key=lambda c: "".join(c).count("DefArt"))
        runs = [infer(c, cache, answers) for c in combos]
        outs = [text for text, _ in runs]
        verdicts = sorted(set(field(o, "Prediction") for o in outs))
        rows.append("| %s | %s | %s | %d | %s |" % (NAMES[lang], sentences[lang][0].replace(" ", "") if lang in ("Jpn", "Chi") else sentences[lang][0],
                                                   " / ".join(str(len(p)) for p in parses), len(combos), ", ".join(verdicts)))
        for n, (c, o) in enumerate(zip(combos, outs), 1):
            details.append("| %s | %d | %s | %s | %s |" % (NAMES[lang], n, " / ".join(str(t.count("DefArt")) for t in (c[0], c[2])),
                                                        field(o, "Prediction"), field(o, "Accommodation")))
        saved = [(lang, runs[0])]
        if len(combos) > 1 and "DefArt" in "".join(combos[-1]):
            saved.append((lang + "-definite", runs[-1]))
        for name, (text, html) in saved:
            with open(os.path.join(RESULTS, name + ".txt"), "w", encoding="utf-8") as f:
                f.write(text)
            with open(os.path.join(RESULTS, name + ".html"), "w", encoding="utf-8") as f:
                f.write(html)
    with open(os.path.join(RESULTS, "summary.md"), "w", encoding="utf-8") as f:
        f.write("# FraCaS 049 in nine languages\n\n")
        f.write("Gold answer: Yes. Options: `%s`. Distinct tree triples: %d.\n\n" % (" ".join(OPTIONS), len(cache)))
        f.write("| Language | Premise 1 | Trees (P1 / P2 / H) | Combinations | Verdicts |\n|---|---|---|---|---|\n")
        f.write("\n".join(rows) + "\n\n")
        f.write("## Every combination of trees\n\n")
        f.write("| Language | # | Definite NPs (P1 / H) | Verdict | Accommodation |\n|---|---|---|---|---|\n")
        f.write("\n".join(details) + "\n")
    print(open(os.path.join(RESULTS, "summary.md"), encoding="utf-8").read())


if __name__ == "__main__":
    main()
