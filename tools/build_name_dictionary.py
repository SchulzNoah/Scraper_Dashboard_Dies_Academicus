"""
Erzeugt data/vornamen_gender.csv aus nam_dict.txt (Jörg Michael, GNU FDL 1.2),
wie es im PyPI-Paket `gender-guesser` enthalten ist.

Aufruf:
    pip download --no-deps --no-binary :all: gender-guesser
    tar xzf gender-guesser-*.tar.gz
    python tools/build_name_dictionary.py gender-guesser-*/gender_guesser/data/nam_dict.txt

Regeln:
  * Häufigkeit in Deutschland (Spalte 12) hat Vorrang, sonst Summe über alle Länder.
  * "mostly male/female" zählt als male/female.
  * Wirklich unisex Namen ("?") bekommen kein Geschlecht -> Fallback im R-Skript.
"""
import csv
import sys
from collections import defaultdict
from pathlib import Path

COUNTRY_OFFSET = 30
GERMANY = 12
SEX = {"M": "male", "1M": "male", "?M": "male",
       "F": "female", "1F": "female", "?F": "female", "?": None}


def freq(ch: str) -> int:
    """nam_dict kodiert Häufigkeiten als ' ', '1'..'9', 'A'..'D'."""
    if ch == " ":
        return 0
    return int(ch, 16) if ch.isdigit() else ord(ch) - 55


def main(src: str, dst: str = "data/vornamen_gender.csv") -> None:
    # name -> gender -> (Häufigkeit DE, Häufigkeit gesamt)
    stats = defaultdict(lambda: defaultdict(lambda: [0, 0]))
    with open(src, encoding="utf-8") as f:
        for line in f:
            if line[0] in "#=":
                continue
            sex, raw_name = line.split()[:2]
            countries = line.rstrip("\n")[COUNTRY_OFFSET:-1]
            de = freq(countries[GERMANY]) if len(countries) > GERMANY else 0
            total = sum(freq(c) for c in countries)
            for name in {raw_name.replace("+", s) for s in ("-", " ", "")}:
                entry = stats[name.lower()][SEX[sex]]
                entry[0] = max(entry[0], de)
                entry[1] = max(entry[1], total)

    rows = []
    for name, by_sex in stats.items():
        # Sortierung: erst Häufigkeit in DE, dann gesamt
        best, (de, total) = max(by_sex.items(), key=lambda kv: (kv[1][0], kv[1][1]))
        if best is not None:
            rows.append((name, best))

    Path(dst).parent.mkdir(parents=True, exist_ok=True)
    with open(dst, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["name", "gender"])
        w.writerows(sorted(rows))
    print(f"{len(rows)} Vornamen geschrieben nach {dst}")


if __name__ == "__main__":
    main(*sys.argv[1:])
