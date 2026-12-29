---
name: carob-yield-stand
description: >-
  Decide whether a reported yield is the observed yield or a yield adjusted for
  missing plants, find the area that was harvested, and fill yield, yield_adj,
  plants_lost, seed_density and plant_density. Use when a dataset has adjusted
  yields, weights per plot, or numbers of plants planted, emerged or harvested
  per plot.
---

# Carob Observed & Stand-Adjusted Yield

An adjusted yield is an estimate of what a plot would have yielded without missing plants. It is not a measurement, so it never goes in `yield`.

## Variables

| Variable | What goes in it |
|---|---|
| `yield` | Observed yield: harvested weight / area that was harvested. Never adjusted for missing plants. |
| `yield_adj` | Yield adjusted for missing plants, **as reported by the source**. Never compute it. |
| `plants_lost` | % of the planted plants that were lost before harvest, in the area harvested for `yield`. |
| `seed_density` | Plants (seeds, tubers, cuttings) planted per ha. |
| `plant_density` | Plants per ha that emerged/survived (at harvest). |

- Fill `seed_density`, and `plant_density` or `plants_lost`, per plot whenever the data allow. Users can then make their own adjustment.
- A constant planting density is `seed_density`, not `plant_density`.
- `yield_marketable`, `fwy_residue`, `dmy_residue` and tuber densities follow the same rule: observed only. There are no variables for their adjusted values; list these under `NOT PROCESSED`.
- If only the marketable yield was reported, fill `yield_marketable` and use `yield = NA`.
- "Adjusted" often means adjusted to a standard moisture, or a mean adjusted for the trial design (lattice, BLUE). Those are not `yield_adj`.

## What to store

| The source gives | Store |
|---|---|
| Observed yield and plant numbers | `yield`, densities, `plants_lost` |
| Observed and adjusted yield | `yield` and `yield_adj` |
| Adjusted yield, and a known proportional adjustment | `yield` calculated back, and `yield_adj` |
| Only an adjusted yield | `yield_adj`; `yield = NA` |
| Only "yield", nothing said | `yield`; add a line to `issues` if the test below suggests that it is adjusted |

## Is it adjusted?

1. Read the data dictionary. Names used so far: `TTYA`, `MTYA` (CIP; `TTYNA`, `MTYNA` are *not* adjusted), `rytha.aj`, `ayld`, `TGrainYld_adj`, `Grn_yld_adj`, "corrected for plant loss", "at full plant density".
2. Do not trust the name alone. In "processed" CIP files the column `yield_fresh` is `TTYA` if the file also has `ttyna`, and `TTYNA` otherwise.
3. Test it. With the weight per plot, compute the area that the source used, `area = weight / yield`:
	- the same area in all plots: observed yield;
	- area proportional to the number of plants harvested (`area / plants` is constant): adjusted yield.

	With two yields, check if `adjusted / observed` equals `planted / harvested`. If the ratio is the same in all plots, it is not an adjustment for missing plants (in `doi:10.21223/SBHNHD` `TTYA` is 0.9 x the observed yield): do not use it as `yield_adj`.
4. Compare both yields with the weight per plot, for all plots. In some plots a yield can be a copy of another column or plot. If the weights are right, compute `yield` from the weights, and list the plots in `issues`.
5. Check that the area in the observed yield is the area that was harvested. If only 10 of 30 plants were harvested **by design** and the weight is divided by the whole plot, the "not adjusted" yield is three times too low. Use weight / area of the 10 plants.

## Which area was harvested?

A plot size in the metadata can be for the whole plot, or for another trial. Do not divide a weight per plot by it without a check.

- Compute `weight / yield` for each reported yield (roots, shoots). That is the area that the source used. Use the same area for all weights of that plot.
- Compare it with the plot size and with `plants planted x spacing`. In `doi:10.21223/NZUS1C` the "Installation" sheet has 40.5 m2 for 150 plants, but the plots had 10 plants (2.7 m2), so that yields were 15 times too low.
- Without a reported yield, compute `plot size / plants harvested` for the plot with most harvested plants. If it is much larger than the spacing, only a net plot was harvested, and yield would be too low. Use the net area if the design of the trial, or that of the same trials with a reported yield, gives it. Otherwise use `NA`, and say why in `issues`.
- A reported harvest index is a good test of the residue: `100 * roots / (roots + shoots)`. It only tests the area if the yield and the residue were not both computed with that same area.

For the cassava trials of IITA, `process_cassava()` in `scripts/varieties_cassava/_functions.R` does this.

## Do the plant numbers match the harvested area?

The number of plants in the plot is not always the number of plants used for the yield. Border plants, or all but a sample, may be left out of the harvest.

- Use harvested plants for `plants_lost` or `plant_density` only if they were counted in the same area as the planted plants, or the plot area.
- Look at `harvested / planted` for each trial:

| Highest ratio in the trial | Meaning |
|---|---|
| 95 to 100%, and most plots are not far below it | Same plants: `plants_lost` can be computed |
| Clearly below 100%, and many plots have exactly that value (17, 25, 33, 36, 71%) | A sample or net plot: do not use the ratio |
| Clearly below 100%, but the values are spread out | Perhaps real losses: look for the protocol |
| Above 100% | Counts are wrong, or for different areas: do not use those plots |

- The value at which it stops can be well above 50%: a net plot of 20 out of 28 plants gives 71%.
- If the number of plants harvested by design is known (e.g. 10), use that as the number planted in the harvested area.
- Plant stand is not the number planted. Stand and harvested plants do not give `plants_lost`.
- Read the remarks per plot. In `doi:10.21223/CEDN2O` "Used40NTPnotNPH" means that the source used the number planted (40), not the number harvested, so these yields are not adjusted.
- Counts that are impossible (80 of 10 plants; no plants but a yield): `plants_lost = NA` for that plot.
- If it is not clear, leave `plants_lost` out, say why in `issues`, and list the counts under `NOT PROCESSED` in `notes`.

## Computing `plants_lost`

In this order:

1. as reported (e.g. 100 - % plants harvested), after the check above;
2. `100 * (1 - harvested / planted)`, if both are for the same area;
3. `100 * (1 - yield / yield_adj)`, only if the adjustment is known to be proportional to **plants**. Not if it also corrects for theft or damage, or for lost cobs, or if `yield > yield_adj` in some plots.

## Going back to the observed yield

- Best: weight per plot / harvested area.
- Otherwise, for a proportional adjustment: `yield = yield_adj * harvested / planted`. The two counts must be the ones that the source used.
- If the source used another method or does not say, do not guess: `yield = NA`.
- If the records are also in another dataset, compare the observed yields with those. Records that did not match before may match now (see `carob-duplicates`).
- Say in a `#` comment and in `notes` that `yield` was calculated back.

## Why we do not adjust

The usual adjustment, `yield * planted / harvested`, assumes that the remaining plants yield as much as they would in a full stand. They often yield more, because they have more space, so the adjusted yield is too high. In maize, this method overestimated yield (Schmildt et al. 2001). In potato, about 25% missing plants gave a loss of about 8% (James et al. 1973). In cassava, yield per plant went up when more than four plants per plot were missing (Pérez et al. 2010).

Corrections with compensation exist. For maize, Zuber (1942) used

`yield * (H - 0.3 * (H - X)) / X`

with `H` plants in a full stand and `X` plants harvested. Vencovsky & Cruz (1991) estimate the 0.3 from the data. The right value depends on the crop, on when the plants were lost, and on whether the gaps are together, so this is left to the user.

## Example

Maize, `doi:10.25502/20180814_1446_HJ`. One plot:

| Source variable | Value |
|---|---|
| Harvested area (`Harea`) | 6.75 m2 (36 plants at 53,333 plants/ha) |
| Plants harvested in the whole plot (`PNoHvst`) | 47 |
| Plants in the net plot (`PNoNP`) | 22 |
| `TGrainYld` | 3.330 t/ha |
| `Grn_yld_adj` | 5.388 t/ha |

```r
yield = r$TGrainYld * 1000,                      # 3330, observed
yield_adj = r$Grn_yld_adj * 1000,                # 5388, as reported
seed_density = 53333,
# AdjHarea = PNoNP / 5.333 plants per m2 (4.13 m2); PNoHvst is for the whole plot
plants_lost = 100 * (1 - r$AdjHarea / r$Harea)   # 39%
```

With `PNoHvst` there would be 47 plants where 36 were planted. The two yields confirm the loss: `1 - 3330 / 5388` is 38%. With Zuber's correction the yield would be 4813 instead of 5388.

## References

- James et al. 1973. American Potato Journal 50: 345-352. <https://doi.org/10.1007/BF02851889>
- Pérez et al. 2010. Euphytica 172: 59-65. <https://doi.org/10.1007/s10681-009-0039-9>
- Schmildt et al. 2001. Pesquisa Agropecuária Brasileira 36: 1011-1018 (has the formulas of Zuber and of Vencovsky & Cruz). <https://doi.org/10.1590/S1678-3921.pab2001.v36.6224>
