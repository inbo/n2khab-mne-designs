# 2026-12-04 Generating the yearly spatial sampling units in SURF_03.4_lentic
# (neglecting panel sets & panels) in the first cycle and counting number of
# sampling units vs number of unique locations per sampling year.
#
# CURRENTLY STILL EXCLUDES 2190_a
#
# The results have been made with the RData file at commit 7c2b0adc, by running:
#
# Rscript -e 'bookdown::render_book("index.Rmd", "bookdown::html_document2",
# params = list(save_rdata = TRUE))'

# First run setup chunk
#
# Then run:

load(file.path(datapath, "binary/results/objects_panflpan5.RData"))

# Filtering and adding needed attributes ----------------------------------

surf_03.4_lentic_yearly_units_cycle1 <-
  scheme_moco_ps_spsubset_targetfag_stratum_sppost_spsamples_calendar %>%
  filter(
    # for now, exclude 2190_a since its sampling frame needs changes
    # XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
    # XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
    !str_detect(stratum, "2190_a"),
    scheme == "SURF_03.4_lentic"
  ) %>%
  mutate(year_sampling = year(date_start)) %>%
  # generating sampling unit x sampling year combinations per panel set, in
  # order to (approximately) select the years from the first cycle (see filter
  # step)
  distinct(
    scheme,
    panel_set,
    targetpanel,
    year_sampling,
    stratum,
    grts_address
  ) %>%
  arrange(pick(everything())) %>%
  # below filter relies on sorting
  filter(
    # first exclude an element of (overlapping) 2nd cycle
    !(panel_set == 1 & targetpanel == "PANEL06" & year_sampling == 2030),
    # main filter step
    (year_sampling %in% year_sampling[1:2] & panel_set == 1) |
      (year_sampling == year_sampling[1] & panel_set == 2),
    # prevent artifact of 2035 sneeking in
    year_sampling <= 2031,
    .by = c(scheme, panel_set, stratum, grts_address)
  ) %>%
  # removing sampling unit overlap between panel sets
  distinct(scheme, stratum, grts_address, year_sampling)

# Compare nr of locs with nr of sps units per sampling year ------------

surf_03.4_lentic_yearly_units_cycle1 %>%
  # only looking at different GRTS addresses, neglecting the sampling units
  distinct(grts_address, year_sampling) %>%
  # count per year
  count(year_sampling, name = "n_locations") %>%
  # joining count of original variant at sampling unit level
  inner_join(
    surf_03.4_lentic_yearly_units_cycle1 %>%
      count(year_sampling, name = "n_sampling_units"),
    join_by(year_sampling),
    relationship = "one-to-one",
    unmatched = "error"
  ) %>%
  # calculate relative difference
  mutate(proportion = n_locations / n_sampling_units)

