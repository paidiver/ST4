# ST4 demo on real data from BODC, step by step
#
# The same steps as demo.R, on real seabed image annotations from the
# abyssal Pacific (see ?bodc_data for the source and licence). Here the strata
# are observers: two people annotated the same 82 images, so each image
# appears once for each observer. Step 7 compares them.
#
# Each step says what question it answers, what the functions do and what to
# look for. The settings each step uses are listed just above it.
#
# Limits of this data (see ?bodc_data):
#   - No image areas are published, so each image is given 1 m². Density is
#     individuals per image, and SUs are built by number of images.
#   - Only images that at least one observer annotated are included, so
#     there are fewer empty images than in a real survey.
#   - Both observer strata hold the same images, so they are not independent
#     samples of the seabed. They show how much the observer changes the
#     results.
#
# To get your own copy of this script to edit:
#   file.copy(system.file("scripts", "demo_bodc.R", package = "ST4"),
#             "demo_bodc.R")

library(ST4)


# ---- 1. Load the data --------------------------------------------------------
#
# The question: what is in the data?
#
# read_counts() reads the counts and the metadata and joins them by id. Each
# id is an image and an observer, e.g. 20180525073903_O1: the image's date and
# time, then Observer 1.

# Settings:
# The two input files, from BODC
counts_file   <- system.file("extdata", "bodc_counts.csv", package = "ST4")
metadata_file <- system.file("extdata", "bodc_metadata.csv", package = "ST4")
# Shown in every printout. CC BY 4.0: the data creators and BODC must be
# credited.
data_citation <- paste(
  "Durden, Bingo and Putts (2026), BODC,",
  "doi:10.5285/5f9b8ce1-0b4d-4061-e063-7086abc0b131 (CC BY 4.0)"
)

survey <- read_counts(counts_file, metadata_file,
                      data_citation = data_citation)
survey

# Counts for the first few rows and labels
survey$comm[1:5, 1:6]

# What the labels are, and whether each is in the published label set
labels <- read.csv(system.file("extdata", "bodc_labels.csv", package = "ST4"))
head(labels)


# ---- 2. Pick one stratum -----------------------------------------------------
#
# The question: which images does the plan cover?
#
# select_stratum() keeps only the rows with the chosen tag in the chosen
# column. Here the strata are the two observers, so this keeps Observer 1's
# view of all 82 images. It also counts the strata in that column (2), which
# step 4 uses.

# Settings:
# The stratum, and the metadata column it is in
stratum    <- "Observer 1"
stratum_by <- "Observer"

one_stratum <- select_stratum(survey, stratum, by = stratum_by)
one_stratum

# A quick check of the data: empty images, individuals per image, rare and
# common taxa
summary(one_stratum)

# What to look for: 15 of the 82 images are empty for Observer 1, and most
# taxa are seen only once.


# ---- 3. Metrics for each image ------------------------------------------------
#
# The question: how much do the metrics vary from image to image?
#
# su_metrics() works out each metric for every image (vegan does the
# calculations). summary() gives the CV, zeros and most variable metric.

# Settings:
# The metrics to work with. See ?su_metrics for all the built-in ones.
metrics <- c("richness", "density", "shannon")

image_metrics <- su_metrics(one_stratum, metrics)
head(image_metrics)
summary(image_metrics)
plot(image_metrics)

# What to look for: high CVs, and Shannon is 0 for most images (one animal
# or none). Single images are too small.


# ---- 4. Number of sample units needed ----------------------------------------
#
# The question: how many SUs per stratum are needed?
#
# Equation 1 of Durden et al. (2016): the SUs needed depend on the CV, the
# difference to detect (delta), power, alpha and the number of strata (2
# observers here, from the data).

# Settings:
# The smallest difference between strata to detect, as a % of the mean
delta <- 40
# The CVs (%) and deltas (%) for the table
table_cv    <- seq(10, 30, 5)
table_delta <- c(20, 30, 40, 80, 100)
# Power, alpha and so on. Run sample_size_control() to see them all.
sample_size_settings <- sample_size_control()

# SUs needed for a range of CVs and deltas (no data used)
needed <- sample_size_table(cv = table_cv, delta = table_delta,
                            control = sample_size_settings)
needed
plot(needed, max_shown = 10)

# With the CVs from the images, designed for the most variable metric
from_images <- sample_size_data(one_stratum, delta = delta, metrics = metrics,
                               control = sample_size_settings)
from_images
plot(from_images)

worst <- which.max(from_images$cv)
cv_estimate <- from_images$cv[worst]
n_needed <- from_images[[paste0("n_delta_", delta)]][worst]
estimates <- data.frame(
  stage = "Single images", units = "1 image", metric = from_images$metric[worst],
  cv = cv_estimate, n_needed = n_needed
)
estimates

# What to look for: far too many SUs with single images.


# ---- 5. Sample unit size curves ----------------------------------------------
#
# The question: how big should an SU be?
#
# su_curve() pools images in many random orders and shows how each metric
# settles as images are added.

# Settings:
# How the curves are drawn. Run su_curve_control() to see the settings.
su_curve_settings <- su_curve_control()
# Seed for the random steps (here and in step 6)
seed <- 1

curves <- su_curve(one_stratum, metrics, control = su_curve_settings,
                   seed = seed)
curves

# Number of images along the bottom, as the areas are not real
plot(curves, x_axis = c("images", "individuals"))

# What to look for: Shannon flattens by about 20 to 30 images, richness keeps
# climbing, density is flat from the start.


# ---- 6. Composite sample units -----------------------------------------------
#
# The question: with SUs of the chosen size, how many are needed?
#
# build_sample_units() groups the images at random into SUs of the chosen
# size. Images left over are dropped.

# Settings:
# There are no image areas, so SUs are built from a number of images
su_type <- "images"
# With only 82 images, SUs of 10 images give 8 SUs, enough to work out a CV.
# Bigger SUs would give too few.
su_size <- 10

sus <- build_sample_units(one_stratum, type = su_type, size = su_size,
                          seed = seed)
sus
summary(sus)
head(sus$members)
summary(su_metrics(sus, metrics))

from_sus <- sample_size_data(sus, delta = delta, metrics = metrics,
                             control = sample_size_settings)
from_sus
plot(from_sus)

# How much less the metrics vary in SUs than in single images
plot(metric_cv(one_stratum, metrics), metric_cv(sus, metrics))

worst <- which.max(from_sus$cv)
cv_estimate <- from_sus$cv[worst]
n_needed <- from_sus[[paste0("n_delta_", delta)]][worst]
estimates <- rbind(estimates, data.frame(
  stage = "Composite SUs", units = paste(su_size, "images"),
  metric = from_sus$metric[worst], cv = cv_estimate, n_needed = n_needed
))


# ---- 7. Compare the observers ------------------------------------------------
#
# The question: does the observer change the results?
#
# The same images, seen by Observer 2. Any difference comes from what each
# observer found, as the reviewer's labels are used for both.

# Settings:
# The other stratum to compare with
other_stratum <- "Observer 2"

other <- select_stratum(survey, other_stratum, by = stratum_by)
summary(other)

# Variation of each metric for single images, Observer 1 against Observer 2
plot(metric_cv(one_stratum, metrics), metric_cv(other, metrics))

# The same SU size for Observer 2, and the SUs it would need
other_sus <- build_sample_units(other, type = su_type, size = su_size,
                                seed = seed)
sample_size_data(other_sus, delta = delta, metrics = metrics,
                 control = sample_size_settings)
plot(metric_cv(sus, metrics), metric_cv(other_sus, metrics))

# What to look for: Observer 2 found more animals (90 against 83) and has
# fewer empty images (10 against 15), so their single images vary a little
# less (richness CV 50% against 62%). With SUs of 10 images both observers
# need 6 SUs, so here the observer changes the detail but not the plan.


# ---- 8. Survey plan ----------------------------------------------------------
#
# The question: how much needs photographing per stratum?

estimates$cv <- round(estimates$cv, 1)
estimates

# In images only, as there are no image areas
images_per_su <- mean(sus$meta$n_images)
cat(n_needed, " SUs per stratum, each about ", round(images_per_su),
    " images.\n", "That is about ", ceiling(n_needed * images_per_su),
    " images per stratum.\n", sep = "")

# Every setting behind the final estimate
run_settings(sus)
run_settings(from_sus)
