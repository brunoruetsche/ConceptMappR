"""Generates the 100 synthetic student maps in this folder (python3 generate.py).

Each map has up to 30 concepts drawn from a pool of 120 labels; 10 % get a typo
(a letter dropped) and 20 % an extra suffix ("x12"), so many labels differ.
Links connect each concept to an earlier one (a tree). Each link gets one of
five linking phrases, some more frequent than others (causes 45 %, leads to 25 %,
results in 12 %, increases 10 %, influences 8 %); 5 % are capitalized ("Causes"),
which the app counts as the same phrase.
"""
import os
import random

random.seed(4)
here = os.path.dirname(os.path.abspath(__file__))
words = ['alpha', 'beta', 'gamma', 'delta', 'energy', 'carbon', 'ocean', 'forest', 'climate', 'policy']
pool = [f"Concept {words[i % 10]} {i // 10}" for i in range(400)]
phrases = ['causes', 'leads to', 'results in', 'increases', 'influences']
weights = [45, 25, 12, 10, 8]


def phrase():
    p = random.choices(phrases, weights)[0]
    return p.capitalize() if random.random() < 0.05 else p

for s in range(100):
    labels = []
    for _ in range(30):
        label = random.choice(pool[:120])
        r = random.random()
        if r < 0.1:
            i = random.randint(1, len(label) - 2)
            label = label[:i] + label[i + 1:]
        elif r < 0.3:
            label = label + f" x{random.randint(0, 50)}"
        labels.append(label)
    labels = list(dict.fromkeys(labels))
    rows = [f"{labels[random.randrange(i)]}\t{phrase()}\t{labels[i]}" for i in range(1, len(labels))]
    with open(os.path.join(here, f"student{s:03}.tsv"), "w") as f:
        f.write("\n".join(rows) + "\n")
