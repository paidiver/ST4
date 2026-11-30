# ST4 demo: planning a seabed image survey
#
# The story
# ---------
# An AUV has photographed the seabed of a marine protected area. Each image
# has been annotated: every animal in it has been counted and identified. The
# images cover several substrata (sand, coarse, hard and mixes of these).
#
# The survey team now wants to plan the next survey. They want to be able to
# tell whether sand and the other substrata differ by 40% in a metric such as
# richness or density. Two questions decide how much seabed to photograph:
#
#   1. How big should one sample unit (SU) be? One image, or several images
#      pooled together?
#   2. How many SUs does each stratum need?
#
# This script follows the team through ST4 step by step. Each step says what
# question it answers, what the function does and what to look for.
#
# The data here is synthetic: made-up values in the same layout as a real
# survey (see ?synthetic_data). To use your own data, change the file paths
# in the settings.
#
# How to run it: run the settings block first, then each step in turn
# (Ctrl+Enter in RStudio runs a line and moves on). Every step only needs the
# ones above it. To get your own copy of this script to edit:
#   file.copy(system.file("scripts", "demo.R", package = "ST4"), "demo.R")

library(ST4)

# ---- Settings ----------------------------------------------------------------
#
# Everything the team might want to change is here, so the steps below never
# need editing.

# The two input files: counts (one row per image, one column per taxon) and
# metadata (one row per image, with its seabed area and strata). Replace
# these with the paths to your own files, e.g. "C:/surveys/my_counts.csv".
counts_file   <- system.file("extdata", "synthetic_counts.csv", package = "ST4")
metadata_file <- system.file("extdata", "synthetic_metadata.csv", package = "ST4")

# Describe or cite the data. It goes with every result and is shown in every
# printout, so results always say where the data came from.
data_citation <- "Synthetic example data from the ST4 package (made-up values)"

# The stratum to plan for, and the metadata column it is in. A stratum is any
# group of images that share a tag: a substratum, a habitat, a depth band, an
# observer.
stratum    <- "sand"
stratum_by <- "Substratum"

# The metrics to work with. Built in: richness, abundance, density, shannon,
# simpson, invsimpson, pielou, simpson_unb, fisher, renyi, tsallis. See
# ?su_metrics for what each is and how to add others.
metrics <- c("richness", "density", "shannon")

# The smallest difference between strata the survey should detect, as a % of
# the mean (delta)
delta <- 40

# The CVs (%) and deltas (%) for the table in step 4. Leave both out of
# sample_size_table() and set power = 0.9 and min_n = 2 to get Table 1 of
# Durden et al. (2016).
table_cv    <- seq(10, 30, 5)
table_delta <- c(20, 30, 40, 80, 100)

# Settings for working out the number of SUs (power, alpha, the fewest SUs
# allowed, ...). Every setting has a default, so only write the ones to
# change, e.g. sample_size_control(power = 0.8). Run sample_size_control() on
# its own to see them all.
sample_size_settings <- sample_size_control()

# How composite SUs are measured: "area" (m² of seabed), "individuals" or
# "images". The size itself is chosen in step 5, after looking at the curves.
su_type <- "area"

# Settings for the SU size curves in step 5. By default images are drawn in
# 1000 random orders, with replacement. Run su_curve_control() to see them.
su_curve_settings <- su_curve_control()

# Seed for the random steps. The same seed gives the same results every time.
seed <- 1


# ---- 1. Load the data --------------------------------------------------------
#
# The question: what is in the data?
#
# read_counts() reads the counts and the metadata and joins them by image id.
# It checks that every image has counts, a seabed area and the same id in
# both files, and stops with a clear message if not.

survey <- read_counts(counts_file, metadata_file,
                      data_citation = data_citation)

# The printout: how many images, taxa and individuals, and how much seabed
survey

# The counts themselves: one row per image, one column per taxon
survey$comm[1:5, 1:6]


# ---- 2. Pick one stratum -----------------------------------------------------
#
# The question: which images does the plan cover?
#
# SUs are built and compared within one stratum, so the team starts with
# sand. select_stratum() keeps only the images tagged "sand" in the
# Substratum column. The match is exact, so "sand" does not pick up
# "sand + hard". It also counts the strata in that column (7 substrata here),
# which step 4 uses.

one_stratum <- select_stratum(survey, stratum, by = stratum_by)
one_stratum

# summary() is a quick check of the data before going further: how many
# images are empty, individuals and area per image, and how many taxa are
# rare (seen once or twice) or common.
summary(one_stratum)

# What to look for: lots of empty images and rare taxa already hint that one
# image is too small to be a good SU.


# ---- 3. Metrics for each image ------------------------------------------------
#
# The question: how much do the metrics vary from image to image?
#
# su_metrics() works out each metric for every image. vegan does the
# calculations; ST4 picks the right vegan function and puts the results in one
# table, one row per image.

image_metrics <- su_metrics(one_stratum, metrics)
head(image_metrics)

# summary() gives the numbers that matter for a survey, not quartiles: the
# mean, the coefficient of variation (CV, the standard deviation as a % of the
# mean), how many zeros, and which metric varies most.
summary(image_metrics)

# metric_cv() gives just the CVs, as a table to work with
metric_cv(one_stratum, metrics)

# The histograms show how each metric is spread across the images, with the
# mean marked
plot(image_metrics)

# Other metrics work the same way. "renyi" gives one column per scale.
# Fisher's alpha is NA for most single images: it needs more animals than
# taxa, and most images hold 0 or 1 animal. Another sign images are too small.
head(su_metrics(one_stratum, c("fisher", "renyi")))

# What to look for: CVs around 100% or more. Most images hold 0 to 2 animals,
# so the metrics swing wildly. That is the problem SUs solve.


# ---- 4. Number of sample units needed ----------------------------------------
#
# The question: how many SUs per stratum would the survey need?
#
# The number comes from Equation 1 of Durden et al. (2016). It depends on how
# much the metric varies (CV), the difference to detect (delta), the power,
# alpha, and the number of strata compared.

# First the general picture: SUs needed for a range of CVs and deltas. No
# survey data goes into this table. With no data it assumes 2 strata.
needed <- sample_size_table(cv = table_cv, delta = table_delta,
                            control = sample_size_settings)
needed

# As a heatmap, coloured by how many SUs are needed. Cells needing more than
# 10 are greyed out, as in the paper. The same CV/delta ratio needs the same
# number, hence the diagonal bands.
plot(needed, max_shown = 10)

# Now with the real CVs from the images. sample_size_data() works out each
# metric's CV and puts it into Equation 1. The number of strata comes from
# the data (7 substrata).
from_images <- sample_size_data(one_stratum, delta = delta, metrics = metrics,
                               control = sample_size_settings)
from_images
plot(from_images)

# The survey has to work for every metric, so it is designed for the one that
# needs the most SUs: the most variable one.
worst <- which.max(from_images$cv)
cv_estimate <- from_images$cv[worst]
n_needed <- from_images[[paste0("n_delta_", delta)]][worst]

# sample_size() is Equation 1 for one CV and delta. Given the same CV and
# number of strata, it gives the same number.
sample_size(cv = cv_estimate, delta = delta, control = sample_size_settings,
            n_strata = one_stratum$settings$n_strata)

# The estimates are kept in a table, to compare at the end
estimates <- data.frame(
  stage = "Single images", units = "1 image", metric = from_images$metric[worst],
  cv = cv_estimate, n_needed = n_needed
)
estimates

# What to look for: hundreds of SUs. With single images as SUs the survey
# would be far too big. Pooling images into bigger SUs smooths out the
# variation. Steps 5 and 6 find out how big.


# ---- 5. Sample unit size curves ----------------------------------------------
#
# The question: how big should an SU be?
#
# su_curve() pools images one at a time in a random order and works out each
# metric after every image added. It does this for many random orders and
# summarises them: the median and the middle 95% at each step. As more images
# are pooled the metrics settle down.

curves <- su_curve(one_stratum, metrics, control = su_curve_settings,
                   seed = seed)

# The printout shows about 10 steps per metric
curves

# The full table for one metric: row 1 is 1 image, row 2 is 2 images pooled,
# and so on, with the seabed area and individuals they cover. Each row is
# summarised over the random orders.
richness_curve <- curves[curves$metric == "richness",
                         c("images", "area", "individuals", "median",
                           "lower", "upper")]
head(richness_curve, 20)

# The curves: one panel per metric, the median line and the middle 95% band.
# Seabed area along the bottom and individuals along the top. Try
# x_axis = c("images", "area") to show the number of images instead.
plot(curves)

# The decision: where the curves flatten out and the bands narrow, adding
# more images changes the metric little. Here that is by about 150 m². There
# is no automatic rule yet, so the team reads it off the curves. Change this
# and run the steps below again to compare sizes.
su_size <- 150


# ---- 6. Composite sample units -----------------------------------------------
#
# The question: with SUs of 150 m², how many are needed?
#
# build_sample_units() groups the sand images at random into SUs of at least
# 150 m². Each image is used once. Images left over that don't fill a whole
# SU are dropped.

sus <- build_sample_units(one_stratum, type = su_type, size = su_size,
                          seed = seed)

# The printout: how many SUs, how many images each, and how many left over
sus

# The same data check as for the images
summary(sus)

# Which images went into which SU
head(sus$members)

# Step by step from images to SUs. Each image and its SU (NA for images left
# over):
images_su <- merge(one_stratum$meta, sus$members, all.x = TRUE)
head(images_su[, c("FileName", "Area_seabed_m2", "SU")])
table(images_su$SU, useNA = "ifany")

# The counts of the images in SU_1, and their totals. The totals are the
# counts for SU_1.
su_1 <- sus$members$FileName[sus$members$SU == "SU_1"]
one_stratum$comm[su_1, 1:6]
colSums(one_stratum$comm[su_1, ])
sus$comm["SU_1", ]

# The metrics now vary much less from SU to SU: no zeros, and much lower CVs
summary(su_metrics(sus, metrics))

# The number of SUs needed, from the CVs of the SUs
from_sus <- sample_size_data(sus, delta = delta, metrics = metrics,
                             control = sample_size_settings)
from_sus
plot(from_sus)

# The headline result: CVs of single images against CVs of the SUs
plot(metric_cv(one_stratum, metrics), metric_cv(sus, metrics))

worst <- which.max(from_sus$cv)
cv_estimate <- from_sus$cv[worst]
n_needed <- from_sus[[paste0("n_delta_", delta)]][worst]
estimates <- rbind(estimates, data.frame(
  stage = "Composite SUs",
  units = paste(su_size, c(area = "m²", individuals = "individuals",
                           images = "images")[[su_type]]),
  metric = from_sus$metric[worst], cv = cv_estimate, n_needed = n_needed
))


# ---- 7. Survey plan ----------------------------------------------------------
#
# The question: what does the team need to photograph?

# How the estimate changed from single images to SUs
estimates$cv <- round(estimates$cv, 1)
estimates

# What it means for the survey, per stratum. The number of images is what
# sets the AUV time.
images_per_su <- mean(sus$meta$n_images)
area_per_su  <- mean(sus$meta[[sus$settings$area]])
cat(n_needed, " SUs per stratum, each about ", round(images_per_su),
    " images (", round(area_per_su), " m²).\n",
    "That is about ", ceiling(n_needed * images_per_su), " images and ",
    round(n_needed * area_per_su), " m² of seabed per stratum.\n", sep = "")

# run_settings() lists every setting behind a result, so the plan can be
# reported and repeated: the stratum, how the SUs were built, the seed, the
# power and alpha. Take one out with $, e.g. run_settings(sus)$seed.
run_settings(sus)
run_settings(from_sus)

# What next: change a setting and run again. For example a smaller delta
# (delta <- 20) needs more SUs, smaller SUs (su_size <- 50) need more of them,
# and su_type <- "individuals" builds SUs by number of animals instead.


# ---- Coming later ------------------------------------------------------------
# These steps will be added as the package grows:
#   - diagnostics for where the curves flatten out (#24, #107)
