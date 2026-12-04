# Large synthetic class (load test)

100 generated student maps (`student000.tsv` … `student099.tsv`, about 30 concepts each) to test
adding and aggregating many maps. They are not realistic content: labels like *Concept ocean 7*,
with typos (a letter dropped) and extra suffixes (*x12*), so that many labels differ. Each link has
one of five linking phrases (*causes* most often, then *leads to*, *results in*, *increases*,
*influences*; a few capitalized), to test **Linking phrases: Most frequent / All**.
`generate.py` recreates them.

**Test:** create a profile, **+ New map → From files or links… → Choose files…**, select all 100 files,
put them into a group, then **⋯ → Aggregate this group…**.

What it showed (MacBook, Chrome):

| Step | Result |
|---|---|
| Adding 100 files (each laid out) | about 9 s, with progress |
| Aggregating, exact matching | 2 s → 957 concepts, 2633 links; at the default threshold (2 of 100) 114 links, 81 of them with several phrases |
| Aggregating, allow typos (2) | 1 s → 102 concepts, 733 links; at the default threshold (25 of 100) 24 links, all with several phrases, e.g. *causes 13 / leads to 10 / results in 6 / influences 2 / increases 1* |

- No overlapping concepts, also with all concepts shown (threshold 1).
- **LLM** matching refuses with a message (far more than 120 different labels) before anything is sent to the model.
- With **All** linking phrases, such a dense map gets crowded in the middle; **Most frequent** is clearer there.

Before the layout fixes, aggregating these maps froze the tab for over a minute.
