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

## Input data

Two CSV files (or data frames), joined by image id:

- **Counts:** one row per image, one column per taxon. The first column
  holds the image ids.
- **Metadata:** one row per image, with the image id (`FileName`), seabed
  area in m² (`Area_seabed_m2`) and one or more columns of strata. Other
  column names can be given to `read_counts()`.

## The demo script

`inst/scripts/demo.R` runs every step on synthetic data (`?synthetic_data`).
Copy it to your working folder, open it and run each step in turn:

```r
file.copy(system.file("scripts", "demo.R", package = "ST4"), "demo.R")
```

Each step says what question it answers, with its settings listed just above
the code. To use your own data, change the file paths in step 1.

Every setting has a default. Change one by giving it to the function, such
as `sample_size_control(power = 0.8)`, or see them all with `sample_size_control()`,
`sample_unit_control()` and `su_curve_control()`. `run_settings()` lists
every setting.

1. **Load the data:** read and join the counts and metadata.
2. **Pick one stratum:** keep the images with one tag, such as sand.
3. **Metrics for each image:** how much richness varies (CV about 94%).
4. **Number of SUs needed:** with single images, about 144.
5. **SU size curves:** the metrics settle by about 150 m².
6. **Composite SUs:** with SUs of 150 m², 6 are needed.
7. **Survey plan:** about 126 images and 920 m² per stratum.

`inst/scripts/demo_bodc.R` runs the same steps on real data from BODC
(`?bodc_data`), with two observers as strata, and compares them.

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
