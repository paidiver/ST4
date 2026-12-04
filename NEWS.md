# ST4 0.1.0

First alpha release, for user testing. The methods work, but the default
settings are not confirmed yet (#42).

## Input and strata

* `st4_data()` loads counts and image metadata into one data frame, one row
  per image, joined by image id. Takes two tables (the usual input) or a
  single table with its taxon columns named; CSV, tab-separated or xlsx
  files, data frames or tibbles. Also reads iFDO image metadata and BODC
  annotations, counted per image and label (reviewed annotations, or those
  of chosen creators). Row names are used as image ids when there is no id
  column (as in vegan's data), and the seabed area is optional. A data
  citation is carried through every result.
* The data is a data frame (`st4_data`) that works with `View()`, `[` and
  dplyr. `su_members()` lists the images in each composite SU.
* `strata_options()` lists each metadata column and its values, with the
  images for each. A stratum is any group of images sharing tags in the
  metadata (substratum, habitat, depth band, site, observer).
* `define_strata()` sets the strata to compare: whole columns (one stratum
  per value, or per combination of several columns) or hand-picked strata
  (`list(Substratum = "sand", Observer = "Observer 1")`; AND across columns,
  OR within one). The result is `st4_strata` data: the same data frame,
  carrying the strata, printed with a table of them (`strata_table()`).
  `get_stratum()` takes out the images of one stratum.
* `su_curve()`, `metric_cv()` and `sample_size_data()` run on every stratum
  of `st4_strata` data, giving one long table with a `stratum` column and
  one column per strata column. One seed covers every stratum.
* `summary()` of the data: empty images, individuals and area per image, rare
  and common taxa.
* `assign_observers()` shares images out between observers for annotation,
  evenly within each tag, with optional images shared by every observer.

## Metrics

* `su_metrics()` calculates metrics for each image or SU, with vegan:
  richness, abundance, density, Shannon, Simpson, inverse Simpson, Pielou,
  unbiased Simpson, Fisher's alpha, Renyi and Tsallis (one column per scale),
  or any metric given as a function.
* `summary()` of the metrics and `metric_cv()` give the mean, CV and zeros of
  each metric.

## Number of sample units

* `sample_size()` and `sample_size_table()`: Equation 1 of Durden et al.
  (2016), for set CVs and deltas. With Durden's settings it matches Table 1.
* `sample_size_data()`: the same with CVs from the data. The number of
  strata compared is the number defined with `define_strata()`.

## Sample unit size

* `su_curve()`: how each metric settles as images are pooled, over many
  random orders, with or without replacement.
* `build_sample_units()`: composite SUs of a set seabed area, number of
  individuals or number of images, built at random within one stratum.

## Plots, settings and output

* Plots of the metrics, the sample size table (heatmap), SUs needed per
  metric, CVs of images against SUs, and SU size curves. Plain base R plots
  that export cleanly from RStudio.
* `sample_size_control()`, `sample_unit_control()` and `su_curve_control()`
  hold every setting, with defaults.
* `run_settings()` lists every setting behind any result.

## Example data

* Synthetic data (600 images) as CSVs, and the same data in iFDO / BODC
  submission format (`?synthetic_data`, `?synthetic_ifdo`).
* Real data from BODC (CC BY 4.0): the KM1808 interobserver comparison, with
  observers as strata (`?bodc_data`).

## Known limits

* Default settings are still to be confirmed (#42).
* No automatic rule yet for where the SU size curves level off (#24, #107).
  The SU size is read off the curves.
* Curves and SUs are made one stratum at a time; plotting several strata
  side by side is planned (#140).
