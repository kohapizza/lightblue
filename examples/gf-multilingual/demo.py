#!/usr/bin/env python3
"""Run FraCaS 049 from the sentences of one language, step by step.

  python3 examples/gf-multilingual/demo.py Fin

The three sentences are read from the terminal. An empty line takes the
sentence of sentences.txt. The environment is the same as for run.py.
"""
import argparse
import os
import re
import subprocess
import sys
import time
import webbrowser

import run

ROLES = ["Premise 1 ", "Premise 2 ", "Hypothesis"]
BANNER = {"Yes": ["#   # #####  ####", " # #  #     #    ", "  #   ####   ### ", "  #   #         #", "  #   ##### #### "],
          "No": ["#   #  ### ", "##  # #   #", "# # # #   #", "#  ## #   #", "#   #  ### "]}


def stored(lang):
    with open(os.path.join(run.HERE, "sentences.txt"), encoding="utf-8") as f:
        return [l.rstrip("\n").split(": ", 1)[1] for l in f if l.startswith("Demo%s: " % lang)]


def normalize(sentence):
    """Drop the final period and the capital of the first word, as the grammars expect."""
    s = sentence.strip().rstrip(".。")
    return s[:1].lower() + s[1:]


def section(out, name):
    m = re.search(r"(?ms)^-+\[%s\]-+\n(.*?)(?=^-+\[)" % re.escape(name), out)
    return m.group(1).rstrip() if m else ""


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("lang", nargs="?", default="Fin", choices=run.LANGS)
    ap.add_argument("--pause", type=float, default=0.8, help="seconds to wait between the steps")
    ap.add_argument("--lightblue", help="path of the lightblue executable (default: stack exec lightblue)")
    ap.add_argument("--no-open", action="store_true", help="do not open the proof diagram in a browser")
    args = ap.parse_args()
    rgl, answers = run.need("GF_RGL"), run.need("FRACAS_XML")
    run.need("LIGHTBLUE")
    pgf = os.path.join(run.BUILD, "Demo.pgf")
    if not os.path.exists(pgf):
        pgf = run.build_grammar(rgl)

    def step(title):
        time.sleep(args.pause)
        print("\n== %s ==" % title)

    print("FraCaS 049 in %s. Type the three sentences (empty line: the stored one)." % run.NAMES[args.lang])
    sentences = []
    for role, default in zip(ROLES, stored(args.lang)):
        typed = input("%s > " % role)
        sentences.append(normalize(typed) if typed.strip() else default)
        if not typed.strip():
            print("%s   %s" % (" " * len(role), default))

    step("1. Syntactic parsing (GF)")
    trees = []
    for role, sentence in zip(ROLES, sentences):
        parses = sorted(run.parse(pgf, args.lang, sentence), key=lambda t: t.count("DefArt"))
        if not parses:
            sys.exit("%s: no parse for \"%s\"" % (role.strip(), sentence))
        trees.append(parses[0])
        print("%s: %d tree(s)\n  %s" % (role, len(parses), parses[0]))

    bank = os.path.join(run.BUILD, "demo_bank.gf")
    with open(bank, "w", encoding="utf-8") as f:
        for label, tree in zip(run.LABELS, trees):
            f.write("lin %s = (%s);\n" % (label, tree))
    command = [args.lightblue] if args.lightblue else ["stack", "exec", "lightblue", "--"]
    command += ["gf", "--treebank", bank, "--answers", answers] + run.OPTIONS
    out = subprocess.run(command, capture_output=True, text=True, check=True).stdout

    step("2. Semantic composition (gfToDts)")
    print(section(out, "Semantic representations"))
    step("3. Type checking (lightblue)")
    for role in ("Premise 1", "Premise 2", "Hypothesis"):
        print("%-10s: %s" % (role, "ok" if section(out, "Type check diagram for " + role) else "failed"))
    print("Accommodation: " + run.field(out, "Accommodation"))
    step("4. Proof search (wani)")
    for sign in ("Positive", "Negative"):
        found = re.search(r"(?ms)^-+\[%s proof search query\]-+\n.*?^(\d+) proof diagram" % sign, out)
        print("%s: %s proof diagram(s)" % (sign, found.group(1) if found else "?"))

    time.sleep(args.pause)
    verdict = run.field(out, "Prediction")
    print("\n" + "\n".join(BANNER.get(verdict, [verdict])) + "\n")
    print("Prediction: %s   Gold: %s" % (verdict, run.field(out, "Gold")))
    if not args.no_open:
        page = os.path.join(run.BUILD, "demo.html")
        subprocess.run(command + ["-s", "html", "-o", page], capture_output=True, check=True)
        webbrowser.open("file://" + page)


if __name__ == "__main__":
    main()
