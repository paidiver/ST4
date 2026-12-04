# ST4 handover notes

## What it is

An (as yet unnamed) R package for planning seabed photo surveys: how big each sample unit
(SU) should be, and how many SUs each stratum needs (Durden et al. 2016,
Equation 1). It's a thin wrapper around vegan, aimed at ecologists, so am trying to keep it simple and friendly, as well as in a way that Jen uses R.

## The flow

![flowchart](../man/figures/flowchart.svg)

Load (`st4_data()`), define strata (`define_strata()`), then plot and
adjust until happy. Anything off the flowchart was removed in #151.

## The data

- `st4_data`: a data frame, metadata then one column per taxon. Settings
  live in `attr(x, "st4")` (see `st4_settings()`).
- `st4_strata`: the same, plus strata from `define_strata()`. Membership is
  worked out on the fly, so subsetting is safe.
- Results are long tables with a `stratum` column, ready for
  `facet_grid(stratum ~ metric)`.

## What's next

1. **Plots (#140)**: ggplot2, starting with the SU curve matrix (rows are
   strata, columns are metrics). The old base plots are gone.
2. **SUs per stratum**: `build_sample_units()` still does one stratum at a
   time.
3. **Survey plan table**: CV, SUs, images and m² per stratum.
4. **Defaults (#42)**: still to be signed off. Post new assumptions there.
5. **User testing workshop (#112, #81)**: still needs planning: the format,
   who comes, and how feedback is gathered. Wider testing is due 15 Jan 2027.
   The paidiverpy workshop is a good template:
   - [paidiverpy docs](https://paidiverpy.readthedocs.io/en/latest/)
   - [Workshop material](https://paidiver.github.io/paidiver-workshop/),
     with links to the sample data
   - [Slides](https://nocacuk-my.sharepoint.com/:p:/g/personal/tobfer_noc_ac_uk/IQCj4SI7zBzuT7-fK5_-lzQwAdrovzhfwDGUM6TDG3pkcd4?e=NHIJwL)
   - [Feedback form](https://forms.cloud.microsoft/pages/responsepage.aspx?id=1LH6uCPtgEGZAC0qeIDpurO4trM5gQJHjGiOo0-RCtNUNDBSVURLMDA0V1U0MklRUE9BOE1KRkRXWi4u&route=shorturl)
6. The rest of the v0.1 milestone (due 26 Feb 2027).

Not confirmed yet: one seed for all strata, one setting value for all
strata and metrics, `n_strata` = strata defined.

## Good to know

- Follow vegan's style, keep messages plain, log changes in `NEWS.md`.
- Branch, PR, auto-merge once CI is green. Board: project 6.
- Only the synthetic and BODC data belong in the repo.
- strata is the term given for metadata/categories on the annotations. Not literally just the substrate as was initially assumed. 