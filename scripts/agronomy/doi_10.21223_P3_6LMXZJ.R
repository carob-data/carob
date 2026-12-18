# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
  "
Dataset for: On-farm potato tuber yields along an altitude gradient in Northern Rwanda

Field experiments were conducted during 2016 and 2017 growing seasons at 24 different farmers' fields representing three different altitudes classes 1800, 2000 and 2400 masl of potato production in Ruhengeri, Rwanda. Since almost no irrigation is practiced by farmers in the study area, all on-farm potato trials were planted under dry-land conditions. Twelve potato fields were set up in a completely randomized block design with four replications at three altitude ranges: 1800 (Ntaruka) 2000 (Nyange) and 2400 (Gataraga) masl in the project action sites of Rwanda. Season 1 trials were planted in April and harvested in August 2016 while season 2 trials were planted in Sep/Oct 2017 and harvested in Dec 2017/Jan 2018. The four treatments consisted of: 1. Fungicide + insecticide + clean seed; 2. Fungicide + insecticide + farmer seed; 3. fungicide only + clean seed; 4. insecticide only + clean seed; 5. the control (no fungicide + no insecticide + clean seed). Two commonly grown varieties were used Kinigi (tolerant to pests and diseases) and Kirundo (highly susceptible to pests and diseases but high yielding). Clean seed was sourced from the Rwanda Agricultural Board research stations while farmers seed was bought from local weekly markets in Musanze district. Net plot size was 8.4 (1.4 X 6 m2) with 80 (40 plants per variety, 20 plants per row) in two rows. Spacing was 0.7 m between rows and 0.3 m between plants.  Fertilization and weed control as well as any other agricultural activities was uniform for all plots of the trial and conformed to local agriculture practices. This included application of NPK 17:17:17 fertilizers at rates of 300 kg/ha (at planting and at first weeding). Weeds were removed whenever it necessary (2-3 times) and this was done by the farmer. Insecticides (Cypermethrin and Abamectin) and fungicides (Metalaxyl and Mancozeb) were sprayed on a bi-weekly basis or whenever signs of pest or disease damage were seen. Metalxyl was sprayed only twice in the first month.  Data were subjected to analysis of variance (ANOVA) using SAS software computer program (SAS 9.3). Mean values of tuber yields across altitudinal classes and treatments were tested for significant differences using the F-test at 5% and were separated using Fisher's least significance difference (LSD) test at P ≤ 0.05. Potato tuber yield data for the two seasons was combined and analyzed together because some plots were lost due to theft.
"
  
issues <- "
	Season 2 exact dates are not given (planted Sep/Oct 2017, harvested Dec 2017/Jan 2018).
	Not clear if NPK 300 kg/ha is the total or per application; total is assumed.
	Coordinates are estimated sector centers.
"

notes <- "
	KIRUNDO and KINIGI are fresh tuber yields in t/ha, reshaped to one row per variety and converted to kg/ha.
	Dictionary codes: CTRL = no fungicide, no insecticide, clean seed; F = fungicide only; I = insecticide only; F+I = fungicide + insecticide; \"Farmer\" (FF+I in the dictionary) = fungicide + insecticide, farmer seed.
	Dates, fertilizer, spacing and irrigation are from the dataset description.
"

  uri <- "doi:10.21223/P3/6LMXZJ"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
    data_organization = "CIP",
    publication = NA,
    project = NA,
    design = "RCBD",
    data_type = "on-farm experiment",
    treatment_vars = "variety;fungicide_used;insecticide_used;seed_source",
    response_vars = "yield",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_date = "2026-11-30",
    carob_LLM = "Claude Opus 5.5",
    carob_completion = 90,
    carob_effort = 2.0
  )
  
  f <- ff[basename(ff) == "Data_onfarm_yield_Rwanda.xls"]
  r <- carobiner::read.excel(f, na=".")
  
  code <- c("CTRL", "F", "I", "F+I", "Farmer")
  leg <- data.frame(
    treatment = code,
    fungicide_used = c(FALSE, TRUE, FALSE, TRUE, TRUE),
    insecticide_used = c(FALSE, FALSE, TRUE, TRUE, TRUE),
    seed_source = c("clean", "clean", "clean", "clean", "farmer")
  )
  i <- match(trimws(r$Treatment), leg$treatment)
  
  geo <- data.frame(
    location = c("Gataraga", "Ntaruka", "Nyange"),
    adm1 = "Northern",
    adm2 = c("Musanze", "Burera", "Musanze"),
    latitude = c(-1.483, -1.460, -1.500),
    longitude = c(29.556, 29.740, 29.660)
  )
  loc <- carobiner::fix_name(r$Location, "title")
  g <- match(loc, geo$location)
  seas <- c("1" = "first", "2" = "second")[as.character(r$Season)]
  
  one <- function(variety, yield) {
    data.frame(
      trial_id = paste(loc, seas, sep="_"),
      country = "Rwanda",
      adm1 = geo$adm1[g],
      adm2 = geo$adm2[g],
      location = loc,
      latitude = geo$latitude[g],
      longitude = geo$longitude[g],
      geo_from_source = FALSE,
      geo_uncertainty = 5000,
      elevation = as.numeric(r[["Altitude (m)"]]),
      season = unname(seas),
      planting_date = ifelse(r$Season == 1, "2016-04", "2017"),
      harvest_date = ifelse(r$Season == 1, "2016-08", NA),
      rep = as.integer(r$Rep),
      treatment = trimws(r$Treatment),
      fungicide_used = leg$fungicide_used[i],
      insecticide_used = leg$insecticide_used[i],
      seed_source = leg$seed_source[i],
      variety = variety,
      crop = "potato",
      yield = as.numeric(yield) * 1000,
      yield_part = "tubers",
      yield_isfresh = TRUE,
      yield_moisture = as.numeric(NA),
      on_farm = TRUE,
      is_survey = FALSE,
      irrigated = FALSE
    )
  }
  
  d <- rbind(
    one("Kirundo", r[["KIRUNDO (t/ha)"]]),
    one("Kinigi", r[["KINIGI (t/ha)"]])
  )
  
  ## plots lost due to theft have no yield
  d <- d[!is.na(d$yield), ]
  
  d$row_spacing <- 70
  d$plant_spacing <- 30
  d$plot_area <- 8.4
  
  ## NPK 17:17:17 at 300 kg/ha
  d$fertilizer_type <- "NPK"
  d$N_fertilizer <- 300 * 0.17
  d$P_fertilizer <- 300 * 0.17 / 2.29
  d$K_fertilizer <- 300 * 0.17 / 1.2051
  
  carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
