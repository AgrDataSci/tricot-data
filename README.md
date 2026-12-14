<!-- badges: start -->
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.17112491.svg)](https://doi.org/10.5281/zenodo.17112491)
[![ProjStatus](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License](https://img.shields.io/badge/license-CC0%201.0-blue.svg)](https://creativecommons.org/publicdomain/zero/1.0/)
<!-- badges: end --> 

<a href="https://github.com/AgrDataSci/maniva"><img src="docs/maniva-logo.svg" alt="Part of maniva" height="64" align="right"></a>

# Global multi-crop agricultural trial data supported by citizen science

The [triadic comparison of technology options (tricot)](https://doi.org/10.1007/s13593-023-00937-1) is a citizen science approach for testing technology options in their target environments, which has been applied to on-farm testing of crop varieties. ‘Triadic’ refers to the sets of three technology options that are compared by each participant. In the approach, participants are invited to test an anonymous set of three technologies (out of a larger number, generally between 5 to 20) randomly assigned. Between 2011 and 2025 the tricot approach was applied in more than 25 countries across Africa, Asia, Europe and Latin America with more than 30 crops.

## Use it

You need no installation and no code.

1. Copy the maniva link.
   ```text
   https://github.com/AgrDataSci/maniva
   ```
2. Paste it into Claude or ChatGPT, on the website or the phone app. These are the assistants we test maniva with. Gemini and Copilot give weaker answers for now, and others such as DeepSeek are untested. If you try one, [tell us how it went](https://forms.gle/iJqjqCWhWVify6mH6).
3. Ask your question in your own words, for example "Which bean varieties did farmers in Tanzania prefer, and which traits drove their choice?"

The assistant finds the trials, fits the ranking models on the farmers' answers, shows the code it ran and cites the data. To keep the answer to the trial data, paste this repository's link instead, `https://github.com/AgrDataSci/tricot-data`. The [glossary](https://github.com/AgrDataSci/maniva/blob/main/GLOSSARY.md) explains words such as trial file, ranking and Parquet.

**AI assistants.** Read [`AGENTS.md`](AGENTS.md), then [`SKILL.md`](SKILL.md).

## Crops and sites currently covered by the dataset

The map below shows the trial sites that are currently available for public use, coloured by crop group. Sites of the same trial within 10 km of each other are drawn as one point. The map uses the Equal Earth projection.

![Trial sites currently in the release, by crop group](docs/trial-locations.png)

---

*The rest of this page is for people who work with the files and code directly.*

## Find a dataset

[`datasets.csv`](datasets.csv) is the finding aid. It lists every trial, one row each, with trial id, crop, taxon, country, data producer, start and end dates, type, management, objective, participants, sites, genotypes, collection moments, ranked traits, the `path` to fetch, file size and license. Start there, filter, then open only the files you need through their `path`.

The current release holds 522 trials and 87,840 sites across 46 crops in 20 countries, from 21 data producers, in `data/`. Of these, 511 are farmer-managed tricot trials, 9 are consumer tests (4 of boiled sweetpotato in Ghana and Uganda, 3 of cassava eba in Nigeria and Cameroon, 1 of potato and 1 of cassava ugali in Rwanda), 1 is a video-based product concept test and 1 is a researcher-managed multi-environment trial of upland rice in farmers' fields of Madagascar. India holds 116 of the trials, 24,386 sites, and the World Vegetable Center 24 trials in Benin, Mali and Tanzania. `companion/` adds 34 researcher-managed mother trials of participatory varietal selection in India, 500 sites, linked to the tricot trials on the same genotypes. The release covers the 64 trials of the first release and adds trials from India, Ethiopia, Central America, Ghana, Nigeria, Laos, Tanzania, Kenya, Uganda, Mozambique, Colombia, Cameroon, Guadeloupe and Madagascar, all in the harmonised format described below.

## Data structure

Each trial is one JSON file at `data/<crop>/<crop>-<iso3>-<trial_id>.json`, for example `data/potato/potato-NGA-88f82a3f073e.json`. The trial id is the only identity of a trial. Trials run on ClimMob keep their ClimMob project id, and older trials from partner files have an id that ends in `v`. Crop and country in the name make a folder easy to scan. `data/` holds tricot trials only, and researcher-managed companion trials sit in `companion/<kind>/<crop>/<crop>-<kind>-<iso3>-<trial_id>.json`. Every file follows release schema v3.0 and has three main parts, and two optional ones.

- **metadata** describes the trial, its producer, contributors, crop, participants, genotypes, funders and every variable in the file.
- **site_data** has one row per site, the farm or household where a package of three genotypes was grown, with coordinates rounded to two decimals, administrative units as defined for the country (`adm1` to `adm5`, then `location` for the village) where recorded, planting dates and participant-level answers. Categorical answers have one spelling across trials, in English.
- **plot_data** is the long table of observations, one row per site, plot, collection moment and trait. Values are stored as text and read according to `value_type` (rank, numeric, date, categorical or multiple), with the `unit` where one applies. Where a trial compared each plot with the farmer's own variety, the answer is a pair of rank rows for the plot, one for its genotype and one for the genotype `Farmer variety` (role `farmer check`), ranked 1 and 2, or 1 and 1 when the farmer said they were the same. Measured values also carry `value_standard` and `unit_standard`, the same value in one unit per trait across trials (kg, kg/ha, cm). `moment_days` is the planned day of the collection moment and `moment_date` is the date it took place at the site, where recorded.
- **genotype_data**, in the files that have it, holds measurements on the genotypes made outside the trial design, such as laboratory assays of the product, one row per genotype, trait and replicate.
- **submission_data**, in the files that have it, gives for each site and form a pseudonymous code of the account that submitted it (`E01`, `E02`, stable within the trial) and the day it was submitted. It lets an analyst account for the enumerator without any identity leaving ClimMob.

The files hold observations only. Model results such as Plackett-Luce estimates are not part of the release; fit them from the rankings in `plot_data` (see `SKILL.md`).

**Coordinates.** Site coordinates are rounded to two decimals, which places the published point within about 800 m of the recorded one. `metadata.location_privacy` states the method and the radius. This protects participants and keeps the points fit for climate and soil data.

**Companion data.** Researcher-managed trials on the same genotypes sit in `companion/`, with their own index, `companion/datasets.csv`. `companion/links.csv` has one row per pair of a tricot trial and a companion trial, with the shared genotypes, villages and seasons, and `companion/genotype-links.csv` one row per shared genotype name. Companion files point to their tricot trials through `metadata.companion_of`, and tricot files carry no companion list, so `n_companions` in `datasets.csv` comes from `links.csv`. The 34 companions in this release are the PVS mother trials of India.

Site and plot rows link through `site_id`. `metadata.variables` lists every column of `site_data` and `plot_data` with its description, harmonised question id, Crop Ontology term, value type and unit. Rankings are the position of each genotype within its site, where 1 is best. Traits, site variables and collection moments have one standard name per concept across trials, after the review by Robert J. Hijmans. `trait_original` keeps the question code of the trial, `metadata.variables[].original_name` the name of a site variable before the standard name, and `standard_moment` in `metadata.study.collection_moments` gives the stage of each moment.

**Concept tests.** One file has `type` "concept testing" in `datasets.csv`, by CIAT and CIRAD, cassava in the Caribbean region of Colombia. Each participant watched videos of three product concepts and named the one they would most and least like to acquire. The file has the same parts as a trial file. The items in `metadata.genotypes` are product concepts, descriptions of seed products that do not exist yet, with `role` "product concept", and no crop was grown. A ranking is a stated preference about a description. The file holds the department and municipality, the kind of cassava the farmer grows (sweet, industrial or both) and its area, the concept the farmer would plant, the reasons given for the choices, translated from Spanish to English, and the farm or interview point rounded to two decimals.

**One field trial, two files.** The Nigeria cassava trials `ce958b0b5b5c` (Tricot23) and `ad2251c812c4` (DyadsTri23) are the same field trial of 2023 to 2025. The socioeconomic team interviewed the man and the woman of each household separately, one in each ClimMob project. The plots, varieties and field measurements are shared, so do not count the two files as independent field observations.

**Top-three ranks.** The upland rice trial of Madagascar (`6f43f975e46v`) is not a tricot trial. Each farmer saw all the varieties of the field, 4 to 21, and chose the three most preferred for each criterion. Every other variety present has rank 4, a tie that orders none of them, as `metadata.study.consistency_warning` says. Treat these ranks as top-three choices with a tied remainder, not as complete orders of three. Rank rows carry the variety code in `plot`, because a rank refers to the variety in the field and not to one plot. The file also holds measured yield and phenology per plot, and the parentage of every variety in `metadata.genotypes`.

**Four entries per farm.** The six Seeds for Needs durum wheat trials of Ethiopia of 2013 to 2015 (`2040b82a76dv`, `b5edb98c108v`, `d3dbaaa331cv`, `242dbdd2acfv`, `32dcffcb8cfv`, `70842ddc55cv`) are not triads. Each farm grew four entries, most often three landraces and one released variety as check, and the farmer ranked them from 1 (best) to 4 (worst) under `overall_performance`, with the plot yield beside it. Plots run from A to D. Five farms hold three ranks only, two of them with a gap (1, 2, 4 and 1, 3, 4), and are published as recorded. A rank of 4 is a real position, so read each site as a complete ranking of four. de Sousa et al. (2021, https://doi.org/10.1038/s42003-021-02463-w) analyse these trials.

**Small trials.** 17 farmer-managed trials have fewer than 15 sites, 146 sites in all. A trial of that size cannot rank its varieties on its own. Treat it as a record of which varieties were tested where, or pool it with other trials of the same crop and programme that share varieties, as the ISSD trials of Ethiopia do. Several of these trials, from the GEF project in India, share no variety with any other trial and are descriptive only. They stay in the release because they hold crops and varieties that few other trials have. To leave small trials out, filter [`datasets.csv`](datasets.csv) on `n_sites`. The 22 mother trials of participatory varietal selection with fewer than 15 sites are small by design, since researchers run them on a few plots.

**Embargoed trials.** [`metadata/embargoed-trials.csv`](metadata/embargoed-trials.csv) registers trials whose producer holds the data until a paper is published. They have no file and no path yet, only the row that describes them, with the producer, the contributors and the condition of release. One trial is registered now, the 2025 sorghum and common bean intercrop trial of the Scuola Superiore Sant'Anna in western Kenya, 1,000 farms and 30 sorghum lines. It is counted in the data paper and its people are credited, and its file joins `data/` once the paper is out.

**Yield.** `yield_plot` is the weight harvested from the plot and `yield` the yield per area in kg/ha. A `yield` with the flag `derived` was computed from the plot weight and the plot area. Where the trial reported no plot area, the area comes from the tricot protocol for the crop, and the yield also carries `plot_area_assumed`. Filter on that flag to keep only yields from reported or published plot areas. `site_data.plot_area_source` says where each plot area comes from. Technicians collected the measured yield and farmers gave the rankings, as `metadata.variables[].observer` records. A zero plot weight is read as not recorded and left out. In the TARI groundnut trials of Tanzania a yield below 100 kg/ha carries `very_low_yield` for review, `submissions_differ` marks a plot weight submitted twice with different values, and `rank_opposite_to_weight` a yield ranking that runs against the weights.

**Lost plots.** ClimMob forms have no conditional questions, so a farmer whose plot was lost still ranked it, and the form filled the middle rank. A lost plot is read from the farmer's own answer. A lost plot the farmer ranked worst or best keeps its rank, flagged `lost_plot_ranked_worst` or `lost_plot_ranked_best`. Where the form imposed the middle rank, that rank is removed and the comparison of the two other plots stays as a pair flagged `pairwise_after_lost_plot`. Rankings are removed where all three plots were lost.

``` text
├── metadata
│   ├── schema_version                      "3.0"
│   ├── changelog (version, date, notes, software)
│   ├── identifier                          concept DOI, https://doi.org/10.5281/zenodo.17112491
│   ├── license                             CC0-1.0
│   ├── study
│   │   ├── id                              trial id, the identity of the file
│   │   ├── code, title, description        ClimMob project code and the trial as described by the producer
│   │   ├── type, objective, experimental_site, unit_of_analysis
│   │   ├── country_iso2, country_iso3, country_name
│   │   ├── source_platform                 ClimMob version the trial came from
│   │   ├── collection_moments (moment, moment_days, standard_moment, visit, assessor)   moment_days is the planned day, counted from the start of the trial
│   │   ├── management, season, design      companion data only (researcher-managed)
│   ├── date (start, end as YYYY-MM-DD)
│   ├── geo_location
│   │   ├── boundingBox (xmin, xmax, ymin, ymax)
│   ├── location_privacy (method, radius_m, admin_names)   coordinates rounded to two decimals, radius 800 m
│   ├── admin_levels (adm1 ... adm5)         what each administrative level is in the country, for example region, zone, woreda
│   ├── data_producer (name, identifier ROR, principal_investigator, email, program, partner)
│   ├── contributors (name, orcid, affiliation, contributorType)
│   ├── crop (name, taxon)
│   ├── participants (total, women, men, not_stated)
│   ├── genotypes (genotype_name, role, release_year, crossing_year, origin, target_trait, remarks)
│   ├── funder (funderName, funderIdentifier ROR, awardTitle, awardNumber)
│   ├── companion_of                        companion data only, the tricot trials the file relates to
│   ├── variables
│   │   ├── level                           site, plot or genotype
│   │   ├── variable_name, original_name, description
│   │   ├── harmonised_id, ontology_id      harmonised question id and Crop Ontology term
│   │   ├── value_type, unit, controlled_vocabulary, observer
├── site_data                               one row per site
│   ├── site_id                             trial id plus package number
│   ├── trial_id, country_iso3, country, crop
│   ├── longitude, latitude                 WGS84, rounded to two decimals
│   ├── geo_source, geo_uncertainty (metres), geo_flag
│   ├── adm1 ... adm5, location             administrative units of the country (metadata.admin_levels), then the village
│   ├── planting_date, plot_area, plot_area_source, ...    and the survey variables listed in metadata.variables
├── plot_data                               one row per site, plot, moment and trait
│   ├── site_id, plot                       plot is the package letter (A, B, C)
│   ├── genotype_name                       null where the variety of the plot is not in the data
│   ├── collection_moment, moment_days      moment and its planned day, the same for every site
│   ├── moment_date                         date the moment took place at the site, null when not recorded
│   ├── trait, trait_id, trait_original
│   ├── value, value_type, unit, flag
│   ├── value_standard, unit_standard       measured values only, the value in the standard unit of the trait
├── genotype_data                           optional, measurements on the genotypes outside the trial design
│   ├── genotype_name, replicate, sample, trait, trait_id, trait_original, value, value_type, unit, flag
├── submission_data                         optional, one row per site and form
│   ├── site_id, collection_moment, submitter_code, submission_date
```

Every field is defined in [`metadata/data-dictionary.csv`](metadata/data-dictionary.csv), and [`metadata/tricot-trial.schema.json`](metadata/tricot-trial.schema.json) is the JSON Schema of a trial file, release schema v3.0.

## Repository structure

``` text
├── data/           tricot trial files, one folder per crop, one JSON per trial
├── companion/      Researcher-managed companion trials, their index and the tables that link them to the tricot trials
├── docs/           Data paper for Scientific Data and the README maps
├── metadata/       Schema, data dictionary, project metadata and the register of embargoed trials
├── datasets.csv    Index of all trials, with the path to each file
├── SKILL.md        Instructions for AI assistants using the data
├── AGENTS.md       Short instructions for AI agents using the data
├── MAINTAINERS.md  Guide for the tricot data managers
├── NEWS.md         What each release added
├── script/         build-parquet.py, which builds the parquet tables attached to each release
```

## Use with AI assistants

This repository is the data layer of [maniva](https://github.com/AgrDataSci/maniva), an open commons for agricultural research. Share that link with an AI assistant to reach the data together with the published evidence, protocols and analytical approaches, or use [`SKILL.md`](SKILL.md) on its own.

## Using the ranking data

To analyse rankings, read the file path from `datasets.csv`, keep the `plot_data` rows where `value_type` is `rank` and the trait does not end in `_vs_local`, convert them to rankings with `gosset::rank_tricot2()`, and fit Plackett-Luce models.

``` r
library("jsonlite")
library("gosset")
library("PlackettLuce")

base = "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/"

# Find the trial in the index
idx = read.csv(paste0(base, "datasets.csv"))
path = idx$path[idx$trial_id == "88f82a3f073e"]

# Load the trial
dat = fromJSON(paste0(base, path))

# Study metadata, and what adm1 to adm5 are in the country of the trial
dat$metadata$study
dat$metadata$admin_levels

# Sites, with the standard column names of schema 3.0
site = dat$site_data
head(site[, c("site_id", "country", "crop", "adm1", "adm2", "location",
              "longitude", "latitude", "geo_source", "farmer_gender", "planting_date")])

# Rankings by collection moment and trait.
# trait is the standard name, the same across trials. trait_original is the
# question code of the trial, and keeps apart two questions on the same trait.
R = dat$plot_data
# comparisons with the farmer variety are pairs within a plot; rank them apart, with id paste(site_id, plot)
R = R[R$value_type == "rank" & !grepl("_vs_local$", R$trait), ]
R$traitmoment = paste(R$collection_moment, R$trait, R$trait_original, sep = " - ")

R = split(R, R$traitmoment)
R = lapply(R, function(x) {
  rank_tricot2(
    data  = x,
    items = "genotype_name",
    input = "value",
    id    = "site_id"
  )
})

mod = lapply(R, PlackettLuce)

# Measured values. value_standard is the value in the standard unit of the
# trait (unit_standard), the same unit in every trial.
Y = dat$plot_data
Y = Y[Y$trait == "yield" & Y$value_type == "numeric", ]

# A yield flagged "derived" was computed from the plot weight and the plot area.
# "plot_area_assumed" marks a protocol plot size, not a reported one. Drop these
# to keep only yields from reported or published plot areas.
Y = Y[!grepl("plot_area_assumed", Y$flag), ]
Y$yield_kg_ha = as.numeric(Y$value_standard)

aggregate(yield_kg_ha ~ genotype_name, data = Y, FUN = median)
```

### Moving code from schema 2.1 to 3.0

Code written for the earlier files needs these changes.

| In schema 2.1 | In schema 3.0 |
|---|---|
| `site_data$country_name`, `site_data$crop_name` | `site_data$country`, `site_data$crop` |
| `coordinate_source`, `coordinate_uncertainty_m`, `coordinate_flag` | `geo_source`, `geo_uncertainty`, `geo_flag` |
| `adm1`, `adm2`, `adm3` as region, district, village | `adm1` to `adm5` as defined for the country in `metadata$admin_levels`, and `location` for the village |
| `gender`, `plot_area_m2` and other site columns | standard names such as `farmer_gender` and `plot_area`. The earlier name of each column is in `metadata$variables$original_name` |
| trait names such as `overallchar` or `yieldperse` | standard names such as `overall_performance`, `yield_plot` (plot weight) and `yield` (kg/ha). The question code of the trial stays in `trait_original` |
| `value` and `unit` for measurements | unchanged, with `value_standard` and `unit_standard` added. Use these to combine trials |
| one flag in `flag` | one or more flags separated by `;`, so test with `grepl()` and not with `==` |
| collection moment labels | unchanged, with `standard_moment` added in `metadata$study$collection_moments` |

The table and column structure is the same. `plot_data` is still one row per site, plot, collection moment and trait, and links to `site_data` through `site_id`.
For more information, check the [gosset package documentation](https://agrdatasci.github.io/gosset/).

## Analysis tables (parquet)

Each release carries every trial in three parquet tables, built from the JSON by [`script/build-parquet.py`](script/build-parquet.py). The links below always point to the latest release, so the tables match a versioned record on Zenodo. The `dev` pre-release holds a rolling build of `main` for the data managers.

| Table | One row per | Source in the JSON |
|---|---|---|
| [`plots.parquet`](https://github.com/AgrDataSci/tricot-data/releases/latest/download/plots.parquet) | plot, collection moment and trait | `plot_data` |
| [`sites.parquet`](https://github.com/AgrDataSci/tricot-data/releases/latest/download/sites.parquet) | site | `site_data` |
| [`variables.parquet`](https://github.com/AgrDataSci/tricot-data/releases/latest/download/variables.parquet) | trial and variable | `metadata.variables` |

Columns are those of the JSON plus `trial_id`, so `rank_tricot2()` reads the plots table as it reads `plot_data`. Use them to pool trials or to filter on site variables. The JSON stays the full record, with the metadata the tables leave out.

## Report an error

The data are maintained by the tricot data managers. If something looks wrong, [open an issue](https://github.com/AgrDataSci/tricot-data/issues/new?template=data-error.md) naming the file, the field and the problem. Corrections are made in the data managers' processing repository and published in the next release.

## Citation

The dataset is archived on [Zenodo](https://doi.org/10.5281/zenodo.17112491). This DOI always resolves to the latest version. Each version also has its own DOI, shown on its Zenodo record. Cite the version you used and name this DOI, so others can find the current one.

> The dataset is dedicated to the public domain under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/). You can use it without restriction. Please cite it, and the publications named in each trial's metadata, so that the farmers, data producers and funders behind the trials get credit.

de Sousa, K., Laporte, M.-A., Abate, L., Abdulmalik, R. O., Abidin, E., Abolore, B., Achigan-Dako, E. G., Adonia, J., Agawini, J., Aglinglo, L. A., Aguilar, A., Ahmed, H. O., Andrade Lopez, R. S., Angudubo, S., Arnaud, E., Asirifi, O., Assefa, T. M., Atieno, E. O., Atieno, M., Attamah, P., … van Etten, J. (2026). Global multi-crop agricultural trial data supported by citizen science (Version v1.9.0) [Dataset]. Zenodo. https://doi.org/10.5281/zenodo.17112491

### BibTeX (dataset)

``` bibtex
@dataset{desousa_tricot_2026,
  author       = {de Sousa, Kauê and Laporte, Marie-Angélique and Abate, Legesse and Abdulmalik, Rekiya O. and Abidin, Erna and Abolore, Bello and Achigan-Dako, Enoch G. and Adonia, Joseph and Agawini, Jonathan and Aglinglo, Lys Amavi and Aguilar, Amilcar and Ahmed, Hauwa Oziohu and Andrade Lopez, Robert Santiago and Angudubo, Stephen and Arnaud, Elizabeth and Asirifi, Ophelia and Assefa, Teshale M. and Atieno, Elly Ouma and Atieno, Mary and Attamah, Patrick and Ayenan, Mathieu and … and van Etten, Jacob},
  title        = {Global multi-crop agricultural trial data supported by citizen science},
  year         = {2026},
  version      = {v1.9.0},
  publisher    = {Zenodo},
  doi          = {10.5281/zenodo.17112491},
  url          = {https://doi.org/10.5281/zenodo.17112491},
  note         = {Dataset}
}
```

