# FraCaS 049 in nine languages

Gold answer: Yes. Options: `--problem 49 --maxdepth 7 --maxtime 60`. Distinct tree triples: 17.

| Language | Premise 1 | Trees (P1 / P2 / H) | Combinations | Verdicts |
|---|---|---|---|---|
| English | a Swede won a Nobel prize | 1 / 1 / 1 | 1 | Yes |
| Swedish | en svensk vann ett nobelpris | 1 / 1 / 1 | 1 | Yes |
| German | ein Schwede gewann einen Nobelpreis | 1 / 1 / 1 | 1 | Yes |
| Dutch | een Zweed won een Nobelprijs | 1 / 1 / 1 | 1 | Yes |
| French | un Suédois a gagné un prix Nobel | 1 / 1 / 1 | 1 | Yes |
| Spanish | un sueco ha ganado un premio Nobel | 1 / 1 / 1 | 1 | Yes |
| Finnish | ruotsalainen voitti Nobel-palkinnon | 4 / 1 / 4 | 16 | Yes |
| Japanese | スウェーデン人はノーベル賞を取りました | 4 / 1 / 4 | 16 | Yes |
| Chinese | 一个瑞典人获得了一个诺贝尔奖 | 1 / 2 / 1 | 2 | Yes |

## Every combination of trees

| Language | # | Definite NPs (P1 / H) | Verdict | Accommodation |
|---|---|---|---|---|
| English | 1 | 0 / 0 | Yes | (none) |
| Swedish | 1 | 0 / 0 | Yes | (none) |
| German | 1 | 0 / 0 | Yes | (none) |
| Dutch | 1 | 0 / 0 | Yes | (none) |
| French | 1 | 0 / 0 | Yes | (none) |
| Spanish | 1 | 0 / 0 | Yes | (none) |
| Finnish | 1 | 0 / 0 | Yes | (none) |
| Finnish | 2 | 0 / 1 | Yes | (none) |
| Finnish | 3 | 0 / 1 | Yes | (none) |
| Finnish | 4 | 1 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Finnish | 5 | 1 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Finnish | 6 | 0 / 2 | Yes | (none) |
| Finnish | 7 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Finnish | 8 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Finnish | 9 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Finnish | 10 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Finnish | 11 | 2 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Finnish | 12 | 1 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Finnish | 13 | 1 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Finnish | 14 | 2 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Finnish | 15 | 2 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Finnish | 16 | 2 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Japanese | 1 | 0 / 0 | Yes | (none) |
| Japanese | 2 | 1 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Japanese | 3 | 1 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Japanese | 4 | 0 / 1 | Yes | (none) |
| Japanese | 5 | 0 / 1 | Yes | (none) |
| Japanese | 6 | 2 / 0 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Japanese | 7 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Japanese | 8 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Japanese | 9 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Japanese | 10 | 1 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Japanese | 11 | 0 / 2 | Yes | (none) |
| Japanese | 12 | 2 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Japanese | 13 | 2 / 1 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Japanese | 14 | 1 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(swede 0)} |
| Japanese | 15 | 1 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)} |
| Japanese | 16 | 2 / 2 | Yes | Premise 1 +{@acc1 : (Σ entity)(nobel_prize 0)}; Premise 1 +{@acc2 : (Σ entity)(swede 0)} |
| Chinese | 1 | 0 / 0 | Yes | (none) |
| Chinese | 2 | 0 / 0 | Yes | (none) |
