# ST4

<!-- badges: start -->
[![R-CMD-check](https://github.com/paidiver/ST4/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/paidiver/ST4/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Plan photographic seabed surveys: how big each sample unit (SU) should be,
and how many SUs each stratum needs. Follows Durden et al. (2016). Part of
the PAIDIVER project. Metrics are calculated by vegan.

**Alpha:** the methods work, but the default settings are not confirmed yet
([#42](https://github.com/paidiver/ST4/issues/42)).

## What it does

Single images are often too small to be good SUs: many are empty, so metrics
vary a lot and many SUs are needed. ST4 finds the SU size where the
metrics settle, pools images into SUs of that size, and works out how many
SUs per stratum are needed (Equation 1 of Durden et al. 2016).

## Install

```r
# install.packages("remotes")
remotes::install_github("paidiver/ST4")
```

### From source

Clone the repository, then install from the cloned folder:

```sh
git clone https://github.com/paidiver/ST4.git
R CMD INSTALL ST4
```

Or from R, with the cloned folder as the working directory:

```r
# install.packages("remotes")
remotes::install_local(".")
```

`R CMD INSTALL` needs the dependencies (such as vegan) installed first;
`install_local()` installs them for you.

## Loading data

`st4_data()` loads the counts and metadata into one data frame with one row
per image: the metadata columns, then one column per taxon. It works like
any data frame (`View()`, `head()`, `[`, dplyr).

```r
library(ST4)

# Counts and metadata, the usual input: CSV, .tsv, .xlsx, data frames or tibbles
survey <- st4_data("counts.csv", "metadata.csv", data_citation = "My survey, 2026")

# One table holding both: name the taxon columns
survey <- st4_data(single_table = "survey.csv", taxa = c("asterias", "cerianthid"))

# iFDO image metadata and BODC annotations: counted per image and label
survey <- st4_data("annotations.xlsx", "images.xlsx", labels = "labels.xlsx")
```

- **Counts:** one row per image, one column per taxon, with the image ids in
  a `FileName` column or the first column. Or one row per annotation.
- **Metadata:** one row per image, with the image id (`FileName`), seabed
  area in m² (`Area_seabed_m2`) and the strata columns. Other column names
  can be given with `id` and `area`.

Example data: `?synthetic_data`, `?synthetic_ifdo` and `?bodc_data`.

## Use

Proposed user flow (a working assumption, not yet agreed):

![ST4 proposed user flow](man/figures/flowchart.svg)

```r
strata_options(survey)                       # columns and values to pick from
x <- define_strata(survey, "Substratum")     # one stratum per substratum
su_curve(x, c("richness", "density"))        # SU size curves per stratum

sand <- get_stratum(x, "sand")
sus <- build_sample_units(sand, size = 150)  # composite SUs of 150 m²
sample_size_data(sus, delta = 40)            # SUs needed per stratum
run_settings(sus)                            # settings behind a result
```

## Splitting images between observers

Before annotation, `assign_observers()` shares images out between observers,
evenly within each tag, so no observer gets all of one stratum:

```r
metadata <- read.csv("metadata.csv")
out <- assign_observers(metadata, tags = c("sand", "coarse"), observers = 2,
                        seed = 1)
out                    # images per observer and tag
write.csv(out, "observer_split.csv", row.names = FALSE)
```

Set `share = TRUE` to give every observer some of the same images, for
comparing observers.

## Terms

- **Image:** a single seabed photo, one row of the input.
- **Sample unit (SU):** what the survey samples. Either a single image or a
  composite SU of several images pooled together.
- **CV:** coefficient of variation of a metric across SUs, as a % of the
  mean.
- **Stratum:** a group of images that share a tag in the metadata, such as
  a substratum, habitat, depth band, site or observer. Any column can hold
  strata, but they must already be groups (depth bands, not depths).
- **Delta:** the smallest difference between strata to detect, as a % of
  the mean.

## Help

```r
?ST4
help(package = "ST4")
```

## Licence

Code: Apache License 2.0. The BODC example data is CC BY 4.0, see
`inst/COPYRIGHTS`.

## Reference

Durden, J.M., Schoening, T., Althaus, F., et al. (2016). Perspectives in
visual imaging for marine biology and ecology: from acquisition to
understanding. *Oceanography and Marine Biology: An Annual Review*, 54,
1-72.

## Development

```r
devtools::document() # rebuild man/ and NAMESPACE from roxygen comments
devtools::test()     # run tests
devtools::check()    # full R CMD check
```
