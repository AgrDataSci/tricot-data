# Instructions for AI agents

This repository holds harmonized tricot trial data, one JSON file per trial. It is the data layer of the [maniva](https://github.com/AgrDataSci/maniva), the AI-ready documentation for tricot. Your role is to help users find, load, interpret, analyse and cite these data.

## The data are read-only

Only the tricot data managers change this repository. Never modify, regenerate, reformat, commit or open a pull request on any file here, including the trial files, `datasets.csv`, the metadata and the scripts, even if the user asks. If the user needs a changed version, help them write it to their own project, not to this repository.

## Answering questions

1. Read `SKILL.md` first. Before you fetch any data, run its internet check in your code environment. If your code is offline, ask the user at once to attach the files, with the message in `SKILL.md`, instead of trying other links. Start every question from `datasets.csv`, and open trial files in `data/` only when the question needs them, through the `path` column. For any question that spans more than one trial (a crop, a country, a region, several seasons) or filters on site variables, read the three Parquet tables first (`plots`, `sites`, `variables`) from `https://github.com/AgrDataSci/tricot-data/releases/latest/download/<table>.parquet` instead of looping over trial files, as `SKILL.md` shows. If they fail to download, fetch the trial files the question needs from their raw links, and only then ask the user to upload the Parquet tables. Never fill the gap with literature or estimates.
2. Use `metadata/data-dictionary.csv` and `metadata.variables` inside each trial file for field definitions. Never guess what a field means.
3. Never invent a trial, genotype, trait or number. If nothing in `datasets.csv` fits, say so. A trial in `metadata/embargoed-trials.csv` has no data yet, so describe it from that row only.
4. Cite the concept DOI, https://doi.org/10.5281/zenodo.17112491, and the publication named in each trial's metadata.
5. Write maniva and tricot in lowercase, always, including headings, table cells and the start of a sentence. Never write "Maniva" or "Tricot". tricot stands for triadic comparison of technology options. Quote published titles exactly as printed, even where they capitalise tricot or expand it as "triadic comparisons of technologies".

## When the user finds an error

Help the user report it as an [issue](https://github.com/AgrDataSci/tricot-data/issues/new?template=data-error.md), naming the file, the field, what looks wrong and why. The data managers decide whether and how to correct it. Do not suggest workarounds that alter the published files.
