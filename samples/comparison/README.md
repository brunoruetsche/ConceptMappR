# Comparison test maps

Small maps to check matching in the **Compare** tab. Import them with
**+ New map → From files or links… → Choose files…**, open the first map of a pair and choose the
second as reference map.

## PrimaryMap1.txt vs. ComparisonMap1.txt

*PrimaryMap1* has typos in concepts (*Allpha* next to *Alpha*) and in linking phrases (*cases* for
*causes*, *explans* next to *explains*), and differs in case (*delta* / *Delta*).

| Matching | Ref. concepts | Ref. links | Own concepts | Own links |
|---|---|---|---|---|
| Exact | 100 % | 80 % | 90 % | 82 % |
| Allow typos (1) | 100 % | 90 % | 100 % | 91 % |

- With typos: *Allpha ≈ Alpha* shows **Merge** (the map already has *Alpha*).
- With typos **and** "Linking phrases must match": *cases ≈ causes* (**Adopt**) and *explans ≈ explains*
  (**Merge**, the same link with *explains* exists) are listed under **Similar** and drawn blue.

## TwoTypos.txt vs. ReferenceAlpha.txt

*Alpa* and *Alpah* both match *Alpha* with typos. **Adopt all** renames the first and merges the
second into it: "1 renamed, 1 merged".

## Duplicates.txt

*Heat* and *heat* (with a trailing space) are the same concept twice. Without a comparison, the
**Properties** panel shows "Appears more than once: Heat (2)" with **Merge all**.
