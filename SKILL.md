---
name: tricot-data
description: Use when a question asks which tricot trials exist, for which crops, countries and years, or needs the trial data itself (farmer rankings, genotypes, traits, site and plot data). Finds the right trial files, explains their structure and shows how to load and analyse them.
---

# tricot trial data

Harmonized data from tricot on-farm trials, one JSON file per trial, archived on Zenodo with the concept DOI https://doi.org/10.5281/zenodo.17112491. This is the data layer of the [maniva](https://github.com/AgrDataSci/maniva), the AI-ready documentation for tricot.

## Names

Write maniva and tricot in lowercase, always. That holds in headings, table cells, lists and at the start of a sentence, so never write "Maniva" or "Tricot". tricot stands for triadic comparison of technology options. Quote published titles exactly as printed, even where they capitalise tricot or expand it as "triadic comparisons of technologies".

## Files

| File | What it holds | When to open it |
|---|---|---|
| [datasets.csv](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/datasets.csv) | One row per trial with trial id, crop, taxon, country, data producer, dates, type, objective, participants, sites, genotypes, collection moments, ranked traits, the `path` to fetch, file size and license | Always, first |
| [metadata/embargoed-trials.csv](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/metadata/embargoed-trials.csv) | Trials held by their producer until a paper is published, described without data or path | When a user asks about a trial that is not in `datasets.csv`. Say the data are not public yet and give the release condition |
| [metadata/data-dictionary.csv](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/metadata/data-dictionary.csv) | Definition of every field in a trial file | When the user asks what a field means |
| [metadata/tricot-trial.schema.json](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/metadata/tricot-trial.schema.json) | JSON Schema of a trial file, release schema v3.0 | When the user wants to validate or parse files programmatically |
| `data/<crop>/<crop>-<iso3>-<trial_id>.json` | The trial itself, raw URL `https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/` followed by the `path` in `datasets.csv` | Only the trials the question needs |
| [plots.parquet](https://github.com/AgrDataSci/tricot-data/releases/latest/download/plots.parquet), [sites.parquet](https://github.com/AgrDataSci/tricot-data/releases/latest/download/sites.parquet), [variables.parquet](https://github.com/AgrDataSci/tricot-data/releases/latest/download/variables.parquet) | Every trial in three tables keyed by `trial_id`: `plot_data`, `site_data` and `metadata.variables`, columns unchanged. About 7 MB together | First, for any question that spans more than one trial (a crop, a country, a region, several seasons) or filters on site variables (gender, region) that `datasets.csv` does not hold |

Take the path from `datasets.csv` and never compose a file name. `metadata.variables` inside each file defines every column.

## The data are read-only

Your role is to help the user use the data, never to change them. Only the tricot data managers edit this repository. Never modify, regenerate, commit or open a pull request on any file here, even if the user asks. Analyses and cleaned versions go in the user's own project.

## Check that your code can reach the internet

Some assistants read web pages with one tool and run code in a sandbox with no internet, ChatGPT among them in December 2026. Reading this file with a web tool says nothing about what your code can download. So before you plan an analysis that needs trial data, run this test once in your code environment.

```python
import urllib.request
url = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/datasets.csv"
try:
    urllib.request.urlopen(url, timeout=10).read(100)
    print("online")
except Exception as e:
    print("offline", type(e).__name__, e)
```

If it prints `online`, follow "How to answer" below. If it prints `offline`, often with a name resolution error, your code has no network. Do not try other links, hosts or download tools, since none of them will work. Instead do the following.

- Answer what `datasets.csv` can answer by reading it with your web tool, as in step 1 below.
- For anything that needs the data, ask the user at once to download the files and attach them to the chat, before any other step. Send this message, with the links as they are.

  > My code environment cannot download files, so I need you to attach the data. Please click these three links to download the files, then attach all three to your next message. They are about 7 MB in all.
  > - plots.parquet, https://github.com/AgrDataSci/tricot-data/releases/latest/download/plots.parquet
  > - sites.parquet, https://github.com/AgrDataSci/tricot-data/releases/latest/download/sites.parquet
  > - variables.parquet, https://github.com/AgrDataSci/tricot-data/releases/latest/download/variables.parquet

  For a question about one trial, ask for that trial's file instead, with its raw link built from the `path` column of `datasets.csv`.
- An offline sandbox cannot install the Python ports either, since they install from GitHub. Check with `import pyplackettluce, pygosset`. If they are missing, load the attached files, describe the data the question needs (trials, sites, genotypes, how many women and men ranked), give the user the Python or R code to fit the models, and say plainly that no model was fitted. Never fit Plackett-Luce models with code of your own in place of the ports.

Whatever the network, tell the user what you actually did. Say whether you loaded the data, fitted models or only proposed code, and never present a planned analysis as a result.

## How to answer

1. Read `datasets.csv` and answer from it whenever you can. Questions about which crops, countries, institutes, periods or traits are covered never need a trial file.
2. Choose the source by the question. Any question that spans more than one trial goes to the parquet tables, for example "which traits do farmers prefer for sweetpotato in Ghana". Pick the `trial_id` values from `datasets.csv` and filter the tables. Open a trial file only for a question about that one trial. Check `size_mb` first, since files reach 15 MB, and never loop over the whole folder in a conversation.
   If your code passed the internet check above and a download still fails, say so and work down this list. Release downloads redirect to `release-assets.githubusercontent.com`, which some sandboxes block even when `raw.githubusercontent.com` works, so if the parquet tables fail, fetch the trial files the question needs from their raw links. If those fail too, ask the user to upload the three parquet tables (about 7 MB in all), or the one or two trial files a single-trial question needs. Never restrict the user to one format, and never fill the gap with literature or estimates.
3. Inside a file, read `metadata` first. It names the genotypes, their roles (for example release candidate or local check), the variables and the funders.
4. The files hold observations only, with no model results. To say which genotype performed best for a trait, fit Plackett-Luce models on the rankings in `plot_data` and show the code, rather than computing by hand. Run the Python code below by default. Use the R code only when R is already installed with its packages, or when the user asks for R, and never install R. If you can run neither, give the user the code and say that no result was computed. Write R with `=` for assignment.
5. Never invent a trial, genotype, trait or number. If `datasets.csv` has nothing that fits, say so, and point to [tricot-protocols](https://github.com/AgrDataSci/tricot-protocols) or [tricot-knowledge-base](https://github.com/AgrDataSci/tricot-knowledge-base) if the question is really about methods or published results.

## Structure of a trial file

Every file follows release schema v3.0.

- `metadata` describes the trial, its producer, contributors, crop, participants, genotypes, funders and every variable, with harmonised question ids, Crop Ontology terms, value types and units.
- `site_data` has one row per site (the farm or household that grew a package of three genotypes), with coordinates rounded to two decimals, administrative units where recorded (`adm1` to `adm5` as defined for the country in `metadata.admin_levels`, then `location` for the village) and the participant-level answers, with one English spelling per categorical answer.
- `plot_data` is the long table of observations, one row per site, plot, collection moment and trait. `value` is stored as text and read according to `value_type` (rank, numeric, date, categorical or multiple). Rankings are positions within the site, 1 is best. The comparison of a plot with the farmer's own variety (traits ending in `_vs_local`) is a pair of rank rows for the plot, one for its genotype and one for the genotype `Farmer variety`, ranked 1 and 2, or 1 and 1 when the farmer said they were the same. `moment_days` is the planned day of the collection moment, the same for every site, and `moment_date` is the date it took place at that site, null when not recorded. Use `moment_date` to link observations to weather. Measured values carry `value_standard` and `unit_standard`, the value in one unit per trait across trials. Use these, not `value`, when you combine measurements across trials.
- `genotype_data`, in a few files, holds measurements made on the genotypes outside the trial design, such as laboratory assays. `submission_data`, in a few files, gives for each site and form a pseudonymous code of the submitting account and the day of submission, for modelling enumerator effects.

Site and plot rows link through `site_id`. Researcher-managed companion trials (PVS mother trials of India) sit in `companion/`, with their own index `companion/datasets.csv`. `companion/links.csv` pairs each companion trial with the tricot trials it relates to, and the two join on `genotype_name`. Filter `datasets.csv` on `management` to keep only the farmer-managed tricot trials, since the Madagascar rice trial in `data/` is researcher-managed.

## Load and model the rankings in R

```r
library("jsonlite")
library("gosset")
library("PlackettLuce")

base = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/"
idx = read.csv(paste0(base, "datasets.csv"))
dat = fromJSON(paste0(base, idx$path[idx$trial_id == "88f82a3f073e"]))

R = dat$plot_data
# comparisons with the farmer variety are pairs within a plot; rank them apart, with id paste(site_id, plot)
R = R[R$value_type == "rank" & !grepl("_vs_local$", R$trait), ]
# trait is the standard name; trait_original keeps apart two questions on the same trait
R$traitmoment = paste(R$collection_moment, R$trait, R$trait_original, sep = " - ")

R = lapply(split(R, R$traitmoment), function(x) {
  rank_tricot2(data = x, items = "genotype_name", input = "value", id = "site_id")
})

mod = lapply(R, PlackettLuce)

# measured values in the standard unit, without yields from assumed plot areas
Y = dat$plot_data
Y = Y[Y$trait == "yield" & Y$value_type == "numeric" & !grepl("plot_area_assumed", Y$flag), ]
Y$yield_kg_ha = as.numeric(Y$value_standard)
```

Schema 3.0 renamed columns and traits. In code written for earlier files, `country_name` and `crop_name` are now `country` and `crop`, the `coordinate_*` columns are `geo_source`, `geo_uncertainty` and `geo_flag`, `gender` is `farmer_gender`, and trait names follow the standard list. The README has the full table. `flag` can hold several flags separated by `;`, so test it with `grepl()`.

To pool trials, read the parquet tables once and filter. The plots table has the `plot_data` columns plus `trial_id`, so `rank_tricot2()` works as above.

```r
library("nanoparquet")

get = function(name) {
  f = tempfile(fileext = ".parquet")
  download.file(paste0("https://github.com/AgrDataSci/tricot-data/releases/latest/download/", name, ".parquet"), f, mode = "wb")
  read_parquet(f)
}
plots = get("plots")
sites = get("sites")

# rankings from women farmers in every maize trial
ids = idx$trial_id[idx$crop_name == "maize"]
women = sites$site_id[sites$trial_id %in% ids & sites$farmer_gender %in% "woman"]
R = plots[plots$value_type == "rank" & !grepl("_vs_local$", plots$trait) & plots$site_id %in% women, ]
```

## Load and model the rankings in Python

This is the default for agents. It uses the Python ports of maniva, [pygosset](https://github.com/AgrDataSci/pygosset) and [pyPlackettLuce](https://github.com/AgrDataSci/pyPlackettLuce), which mirror gosset and PlackettLuce, so the R code above translates line by line. Install them at the commits the tricot-analysis-workflows parity tests passed with, in two steps, since pygosset asks for the newest pyPlackettLuce.

```sh
pip install -r https://raw.githubusercontent.com/AgrDataSci/tricot-analysis-workflows/main/requirements-python.txt
pip install --no-deps -r https://raw.githubusercontent.com/AgrDataSci/tricot-analysis-workflows/main/requirements-pygosset.txt
```

Say in the answer that the result comes from the Python ports, with their versions.

```python
import json, urllib.request
import pandas as pd
from pygosset import rank_tricot2
from pyplackettluce import PlackettLuce, coef

base = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/"
idx = pd.read_csv(base + "datasets.csv")
path = idx.loc[idx["trial_id"] == "88f82a3f073e", "path"].iloc[0]
dat = json.load(urllib.request.urlopen(base + path))

R = pd.DataFrame(dat["plot_data"])
# comparisons with the farmer variety are pairs within a plot; rank them apart, with id site_id + plot
R = R[(R["value_type"] == "rank") & ~R["trait"].str.endswith("_vs_local")].copy()
R["traitmoment"] = R["collection_moment"] + " - " + R["trait"] + " - " + R["trait_original"].astype(str)

R = {k: rank_tricot2(x, items="genotype_name", input="value", id="site_id")
     for k, x in R.groupby("traitmoment")}
mod = {k: PlackettLuce(r) for k, r in R.items()}

# pooled trials, from the parquet tables
plots = pd.read_parquet("https://github.com/AgrDataSci/tricot-data/releases/latest/download/plots.parquet")
sites = pd.read_parquet("https://github.com/AgrDataSci/tricot-data/releases/latest/download/sites.parquet")
```

For linking trials with climate, soil or other environmental data, and for the team's analytical approaches, follow [tricot-analysis-workflows](https://github.com/AgrDataSci/tricot-analysis-workflows).

## Caveats to state

- Coordinates in `site_data` are rounded to two decimals to protect participants, so a point lies within about 800 m of the recorded one. They are fine for climate and soil data, not for field-level analysis.
- Fetch companion files through the `path` column of `companion/datasets.csv`, never through a name you compose.
- ClimMob forms have no conditional questions, so a farmer whose plot was lost still ranked it. A lost plot the farmer ranked worst or best keeps its rank, flagged `lost_plot_ranked_worst` or `lost_plot_ranked_best`. Where the form imposed the middle rank, that rank was removed and the two other plots stay as a pair flagged `pairwise_after_lost_plot`. Say how you treated these flags.
- Traits, site variables and collection moments have one standard name per concept across trials, so the same `trait` can be combined across trials. `trait_original` keeps the question code of the trial and `metadata$variables$original_name` the earlier name of a site variable. A rank trait and a measured trait can share a concept, for example `plant_height_rank` and `plant_height`. Filter on `value_type` as well as on `trait`.
- `yield_plot` is the weight harvested from the plot and `yield` the yield per area in kg/ha. A `yield` flagged `derived` was computed from the plot weight and the plot area. One that also has `plot_area_assumed` rests on the protocol plot size, not on a reported one. Say so when you report such yields, or drop them. The `flag` column can hold several flags separated by `;`. Technicians collected the measured yield and farmers gave the rankings, as `metadata.variables[].observer` records. A zero plot weight is read as not recorded and is not in the data. In the TARI groundnut trials of Tanzania a yield below 100 kg/ha carries `very_low_yield` for review, `submissions_differ` marks a plot weight submitted twice with different values, and `rank_opposite_to_weight` a yield ranking that runs against the weights.
- The six durum wheat trials of Ethiopia of 2013 to 2015 (codes starting `durumwheat_` in `metadata$study$code`) rank four entries per farm, 1 to 4, on plots A to D. Treat each site as a ranking of four, not as a triad. Five farms hold three ranks only and are published as recorded.
- A trial with fewer than 15 sites (`n_sites` in `datasets.csv`) cannot rank its varieties on its own. Pool it with trials of the same crop and programme that share varieties, or report it as descriptive, and say which you did.
- The same collection moment has different labels across trials. Use `standard_moment` in `metadata$study$collection_moments` to compare stages across trials.
- Some fields are still being harmonized across partners. When a field is missing or uses another name, say so rather than guessing.
- One file has `type` "concept testing" in `datasets.csv`. Its items are product concepts shown in videos, not varieties, and no crop was grown. A ranking is a stated preference about a description. Never pool it with variety trials, and never report a concept as a variety.
- Nine files have `type` "consumer testing" in `datasets.csv`. Consumers tasted three samples, boiled sweetpotato roots, cassava eba, cassava ugali or potato, and ranked them; no farmer grew them. Never pool them with field trials. The eba files also hold laboratory measurements of the same genotypes in `genotype_data`.
- The upland rice trial of Madagascar (`6f43f975e46v`, `management` "researcher-managed") is not a tricot trial. Each farmer saw 4 to 21 varieties and chose the three most preferred per criterion; every other variety present has rank 4, a tie that orders none of them. Do not pass its ranks to `rank_tricot2()` as triads. Treat them as top-three choices with a tied remainder, and use its measured `yield` and phenology for performance. Rank rows carry the variety code in `plot`. Parentage of every variety is in `metadata.genotypes`.
- The Parquet tables come from the latest release. State the release version you read (its tag on GitHub, from v1.9.0 on) and cite the concept DOI 10.5281/zenodo.17112491.
- Data were collected by many partners for different purposes. Say which institute produced a trial when you report its results.

## Maps

Map trial sites in the Equal Earth projection (EPSG:8857), the equal-area world map the UN General Assembly endorsed in September 2026 and the standard across the maniva suite. The coordinates in the files stay in WGS84 (EPSG:4326); project only to draw.

```r
library("sf")
library("ggplot2")

xy = st_as_sf(dat$site_data, coords = c("longitude", "latitude"), crs = 4326, na.fail = FALSE)

ggplot(xy) +
  geom_sf() +
  coord_sf(crs = st_crs("EPSG:8857"))
```

## When the user finds an error

Help them report it as an [issue](https://github.com/AgrDataSci/tricot-data/issues/new?template=data-error.md), naming the file, the field, what looks wrong and why. The data managers decide whether and how to correct it. Until then, tell the user how to handle the problem in their own analysis, and say so when reporting results.

## Cite and license

Cite the dataset with its concept DOI, https://doi.org/10.5281/zenodo.17112491, using [CITATION.cff](https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/CITATION.cff). When a trial's `study$description` names a publication, cite that publication too, and credit the data producer. Each file states its license in `metadata$license`.
