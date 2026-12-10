# Companion trials

Researcher-managed trials on the same material as the tricot trials of `data/`. They are not tricot trials. They are here so the two can be analysed together, for example to compare farmer rankings with measured performance in mother trials.

| Folder | What | Trials |
|---|---|---|
| `pvs/<crop>/` | Participatory varietal selection mother trials on host farms, India, rice and bread wheat, 2011 to 2016 | 34 |

Every file uses the same schema as the tricot trials, so the code that reads one reads the other.

## Files

- `datasets.csv` lists the companion trials, one row each, with the same columns as the main `datasets.csv` and `n_tricot_trials`, the number of tricot trials each one relates to.
- `links.csv` is the connector. One row per pair of a tricot trial and a companion trial, with both file paths, the reason for the link, the number of shared genotypes, linked sites or shared villages, and `periods_overlap`, which says whether the two trials overlap in time.
- `genotype-links.csv` has one row per tricot trial, companion trial and genotype name they share. The PVS mother trials link to the tricot trials of India by crop, season and district rather than by shared genotype names, so it has no rows yet.

tricot files carry no link to companion files. Start from `links.csv`.

```r
base = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/"
links = read.csv(paste0(base, "companion/links.csv"))
l = links[links$trial_id == "08735767844v", ]
pvs = lapply(paste0(base, l$companion_file), jsonlite::fromJSON)
```

The data managers build the two tables from `metadata.companion_of` of the companion files. Do not edit them by hand.
