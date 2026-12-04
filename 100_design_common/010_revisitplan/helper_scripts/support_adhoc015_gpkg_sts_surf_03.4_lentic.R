# 2026-11-20 Generating the spatial sampling units (per panel_set) of specific
# types in SURF_03.4_lentic as a spatial object with selected sampling unit
# attributes & temporal attributes (first cycle only) and using the actual
# sampling unit geometries. Optionally writing this to a Geopackage.
#
# CURRENTLY STILL EXCLUDES 2190_a
#
# The aim is to be able to visit spatial sampling units from a later panel in an
# earlier year, to anticipate sampling unit replacements that happen later on.
#
# This shifting is to be carried out at the panel_set x stratum x spatial
# poststratum (sp_poststratum) level.
#
# The results have been made with the RData file at commit ec1693f0, by running:
#
# Rscript -e 'bookdown::render_book("index.Rmd", "bookdown::html_document2",
# params = list(save_rdata = TRUE))'

# First run setup chunk
#
# Then run:

load(file.path(datapath, "binary/results/objects_panflpan5.RData"))


# Spatial object of lentic locations with unique GRTS address -------------

grts_lentic_sf <-
  stratum_grts_spsamples_lentic_sf %>%
  distinct(grts_address_final, polygon_id, geom)


# Filtering and adding needed attributes ----------------------------------

surf_03.4_lentic_sts_cycle1 <-
  scheme_moco_ps_spsubset_targetfag_stratum_sppost_spsamples_calendar %>%
  # adding type
  inner_join(
    n2khab_strata,
    join_by(stratum),
    relationship = "many-to-one",
    unmatched = c("error", "drop")
  ) %>%
  filter(
    # for now, exclude 2190_a since its sampling frame needs changes
    # XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
    # XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
    type != "2190_a",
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
    type,
    stratum,
    sp_poststratum,
    grts_address,
    grts_address_final,
    last_type_assessment = assessment_date,
    last_type_assessment_in_field = assessed_in_field,
    last_inaccessible = inaccessible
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
    .by = c(scheme, panel_set, type, stratum, grts_address, grts_address_final)
  ) %>%
  # adding domain partition (spatial attribute)
  inner_join(
    domainpart_grts_n2khab,
    join_by(grts_address_final == grts_address),
    relationship = "many-to-one",
    unmatched = c("error", "drop")
  ) %>%
  # flattening year_sampling to obtain the spatial sampling units (stratum x
  # grts_address) per panel set
  summarise(
    sampling_years =
      str_flatten(sort(unique(year_sampling)), collapse = "|") %>% factor(),
    .by = c(
      scheme,
      panel_set,
      targetpanel,
      type,
      stratum,
      sp_poststratum,
      domain_part,
      grts_address,
      grts_address_final,
      last_type_assessment,
      last_type_assessment_in_field,
      last_inaccessible
    )
  ) %>%
  arrange(
    scheme,
    panel_set,
    targetpanel,
    type,
    stratum,
    sp_poststratum,
    grts_address
  ) %>%
  # adding the geometry (and polygon_id: as a referral to watersurfaces_hab &
  # watersurfaces data source) of each grts_address_final
  inner_join(
    grts_lentic_sf,
    join_by(grts_address_final),
    relationship = "many-to-one",
    unmatched = c("error", "drop")
  ) %>%
  st_as_sf(sf_column_name = "geom") %>%
  relocate(polygon_id, sampling_years, .after = grts_address_final)


# Optionally write to Geopackage ------------------------------------------

if (FALSE) {
  gpkg_path <- file.path(
    datapath,
    "binary/results/surf_03.4_lentic_sts_cycle1_excl2190a.gpkg"
  )
  surf_03.4_lentic_sts_cycle1 %>%
    st_write(
      file.path(
        datapath,
        "binary/results/surf_03.4_lentic_sts_cycle1_excl2190a.gpkg"
      ),
      delete_dsn = TRUE
    )
}

# Application: compare nr of locs with nr of sps units per panel ------------

# This is for the within-panel level! A similar approach at year level can
# be found in support_adhoc016_spsunits_vs_locs_surf_03.4_lentic.R

surf_03.4_lentic_sts_cycle1 %>%
  st_drop_geometry() %>%
  # only looking at different GRTS addresses, neglecting the sampling units
  distinct(panel_set, targetpanel, grts_address, sampling_years) %>%
  # count per panel set & targetpanel
  count(panel_set, targetpanel, sampling_years, name = "n_locations") %>%
  # joining count of original variant at sampling unit level
  inner_join(
    surf_03.4_lentic_sts_cycle1 %>%
      st_drop_geometry() %>%
      count(panel_set, targetpanel, sampling_years, name = "n_sampling_units"),
    join_by(panel_set, targetpanel, sampling_years),
    relationship = "one-to-one",
    unmatched = "error"
  ) %>%
  # calculate relative difference
  mutate(proportion = n_locations / n_sampling_units)
