# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Abstract says Alupe (Nairobi), but KALRO Alupe is in Busia County (0.503 N, 34.127 E); adm1 set to Busia.
# Abstract mentions July 2018, while Excel planting dates are 2017-03-21; data dates kept.
# Striga counts were not included in the data file despite trial title.
#
## NEW VARIABLES
# threshing_percentage: grain weight as percentage of dry panicle weight, %
# plant_vigor: seedling vigor score, 1-3 scale
# agronomic_score: visual agronomic score, 1-5 scale
# disease_pressure: overall plot disease pressure score, 1-9 scale
# pest_pressure: overall plot pest pressure score, 1-9 scale
#
## NEW VALUES
# disease: leaf blight; anthracnose
#
## MISSING
# harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer


carob_script <- function(path) {
   
"The trial was conducted to evaluate the reaction of different sorghum varieties to striga. Significant losses in sorghum biomass and grain yield occur in sub‐Saharan Africa due to infection by the root‐parasitic weed Striga hermonthica. This trial will assist in selecting striga tolerant varieties that can be cultivated in striga infested fields. The ontents of this data set include the plant height, number of plants that germinated, time to flower, date of maturity, pest and disease scores, grain weight and the yield. The trial was conducted in Alupe (Nairobi) from July, 2018. Data collection began from the second week after planting. Sixteen different sorghum varieties were evaluated."
   
   uri <- "doi:10.21421/D2/NIBHAU"
   group <- "varieties_sorghum"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0, 
      data_organization ="ICRISAT", 
      publication= NA, 
      project= NA, 
      data_type= "experiment", 
      response_vars= "yield;plant_height;flowering_days;maturity_days;seed_weight;disease_severity;pest_incidence", 
      treatment_vars = "variety", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2024-11-21"
   )
   
   f <- ff[basename(ff)=="Data file of sorghum cultivars to determine their reaction to striga.xlsx"]
   
   r1 <- carobiner::read.excel(f, sheet = "Sheet1")
   r2 <- carobiner::read.excel(f, sheet = "Sheet2")
   
   ### Processing (GW / (GY * 100) = 4.8 m2 exactly on all 48 plots)
   plot_area <- 4.8
   d1 <- data.frame(
      plot_id = as.character(r1$`Plot no`),
      rep = as.integer(r1$`Replication number`),
      block_id = as.character(r1$`Block number`),
      variety_pedigree = r1$`Entry name`,
      variety = r1$Genotypes,
      treatment = r1$Genotypes,
      planting_date = as.character(as.Date(r1$Dop, origin = "1899-12-30")),
      flowering_days = r1$`Days to flowering`,
      flowering_date = as.character(as.Date(r1$Flo_C_day, origin = "1899-12-30")),
      plant_height = r1$PH_M_cm,
      plant_vigor = r1$`Plant vigour 1_3`,
      agronomic_score = r1$`Agronomic score`,
      disease_pressure = r1$DisPressure,
      pest_pressure = r1$`Pest Pressure`,
      striga_trial = TRUE,
      striga_infected = TRUE,
      stress = "weeds;disease;pests",
      maturity_days = r1$Mat_C_day,
      maturity_date = as.character(as.Date(r1$Mat_date_jd, origin = "1899-12-30")),
      plot_area = plot_area,
      #plant_density = 10000 * r1$`Stand after thinning` / plot_area,
      plant_density = 10000 * r1$Plant_stand / plot_area,
      head_density = 10000 * r1$PcleHvNo_Ct_pclePlot / plot_area,
      threshing_percentage = r1$thresh,
      yield = r1$GY * 1000, ## kg/ha
      crop = "sorghum",
      trial_id = "1",
      country = "Kenya",
      adm1 = "Busia",
      location = "Alupe",
      latitude = 0.50306738,
      longitude = 34.1272343,
      geo_from_source = FALSE
   )
   
   d2 <- data.frame(
      plot_id = as.character(r2$`Plot no`),
      rep = as.integer(r2$`Replication number`),
      seed_weight = r2$GW_100grnM_g * 10
   )
   
   d <- merge(d1, d2, by = c("rep", "plot_id"), all.x = TRUE)
   
   d$on_farm <- FALSE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$yield_part <- "grain"

   ## Specific diseases and pests in long table
   dlong <- carobiner::bindr(
      data.frame(trial_id = "1", plot_id = as.character(r1$`Plot no`), disease = "leaf blight", disease_severity = as.character(r1$`leaf blight`), severity_scale = "1-9"),
      data.frame(trial_id = "1", plot_id = as.character(r1$`Plot no`), disease = "anthracnose", disease_severity = as.character(r1$`Anthracnose score`), severity_scale = "1-9"),
      data.frame(trial_id = "1", plot_id = as.character(r1$`Plot no`), pest_species = "stem borer", pest_incidence = as.integer(r1$SB)),
      data.frame(trial_id = "1", plot_id = as.character(r2$`Plot no`), pest_species = "Spodoptera frugiperda", pest_incidence = as.integer(r2$FAW))
   )
   dlong <- dlong[!is.na(dlong$disease_severity) | !is.na(dlong$pest_incidence), ]

   carobiner::write_files(path, meta, d, long = dlong)
}

