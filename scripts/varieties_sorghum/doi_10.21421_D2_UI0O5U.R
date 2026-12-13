# R script for "carob"
# license: GPL (>=3)

## NOTES
# SY is dry matter forage yield (mean 22.87 t/ha main, 8.47 t/ha ratoon in Vinutha et al. 2017); mapped to yield and dmy_total.
# Ratoon crop regrew after main crop harvest (80 DAP); planting_date is left NA on ratoon rows.
#
## NEW VARIABLES
# forage_ash: forage ash content on dry matter basis, %
# forage_NDF: forage neutral detergent fiber on dry matter basis, %
# forage_ADF: forage acid detergent fiber on dry matter basis, %
# forage_ADL: forage acid detergent lignin on dry matter basis, %
# forage_ME: forage metabolizable energy, MJ/kg
# forage_IVOMD: forage in vitro organic matter digestibility, %
# forage_dhurrin: forage dhurrin concentration, mg/kg
# ratoon_score: visual ratooning score at 8 weeks after main harvest, 1-5 scale
# is_ratoon: logical indicating ratoon crop (TRUE) vs main planted crop (FALSE)

carob_script <- function(path) {
   
"The experimental design adopted was an alpha lattice design with 2 replications and 6 entries in 6 blocks, with 4 rows of each entry in 0.2 ha. The field was fertilized with diammonium phosphate at 80 kg/ha and 40 kg KCl/ha."
   
   uri <- "doi:10.21421/D2/UI0O5U"
   group <- "varieties_sorghum"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2, 
      data_organization ="ICRISAT", 
      publication="doi:10.17138/TGFT(5)40-49", 
      project=NA, 
      design = "alpha lattice",
      data_type= "experiment", 
      response_vars= "yield;fwy_total;dmy_total;plant_height;residue_N", 
      treatment_vars = "variety", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2024-12-03"
   )
   
   f1 <- ff[grepl("Main crop", basename(ff))]
   f2 <- ff[grepl("Ratoon crop", basename(ff))]
   
   r1 <- carobiner::read.excel(f1, na = c("", "NA"))
   r2 <- carobiner::read.excel(f2, na = c("", "NA"))
   
   ### Processing main_crop field
   d1 <- data.frame(
      plot_id = as.character(r1$`Plot No`),
      rep = as.integer(r1$`Replication number`),
      variety = r1$Genotype,
      treatment = r1$Genotype,
      season = "kharif",
      is_ratoon = FALSE,
      plant_height = r1$Plantht * 100,
      fwy_total = r1$`Fresh weight` * 1000,
      dmy_total = r1$SY * 1000,
      yield = r1$SY * 1000,
      residue_N = r1$Ndm * 10,
      forage_ash = r1$Ash,
      forage_NDF = r1$Ndfdm,
      forage_ADF = r1$Adfdm,
      forage_ADL = r1$Adldm,
      forage_ME = r1$Me,
      forage_IVOMD = r1$Ivomd,
      forage_dhurrin = as.numeric(r1$Dhurrin),
      ratoon_score = r1$`Ratoon scoring`,
      planting_date = "2014-07-15",
      harvest_date = as.character(as.Date("2014-07-15") + 80),
      harvest_days = 80,
      crop = "sorghum",
      N_fertilizer = 18 * 80 / 100 + 145 * 46 / 100,
      P_fertilizer = 20.1 * 80 / 100,
      K_fertilizer = 40 * 49.8 / 100,
      fertilizer_dap = "0(50.4);21(66.7)",
      plot_area = 4.8,
      row_spacing = 60,
      plant_spacing = 20,
      fertilizer_type = "DAP;urea;KCl",
      irrigated = FALSE,
      adm1 = "Telangana",
      adm2 = "Hyderabad",
      location = "ICRISAT Patancheru",
      country = "India",
      latitude = 17.51803, 
      longitude = 78.27904,
      trial_id = "1"
   )
   
   ### Processing ratoon crop field
   d2 <- data.frame(
      plot_id = as.character(r2$`Plot No`),
      rep = as.integer(r2$`Replication number`),
      variety = r2$Genotype,
      treatment = r2$Genotype,
      season = "rabi",
      is_ratoon = TRUE,
      plant_height = r2$`Ratoon Plant height` * 100,
      fwy_total = r2$`Fresh weight` * 1000,
      dmy_total = r2$`Ratoon SY` * 1000,
      yield = r2$`Ratoon SY` * 1000,
      residue_N = r2$`Ratoon ndm` * 10,
      forage_ash = r2$Ash,
      forage_NDF = r2$`Ratoon ndfdm`,
      forage_ADF = r2$`Ratoon adfdm`,
      forage_ADL = r2$`Ratoon adldm`,
      forage_ME = r2$`Ratoon me`,
      forage_IVOMD = r2$`Ratoon ivomd`,
      forage_dhurrin = as.numeric(r2$`Ratoon Dhurrin`),
      ratoon_score = NA_real_,
      planting_date = NA_character_,
      harvest_date = as.character(as.Date("2014-07-15") + 160),
      harvest_days = 80,
      crop = "sorghum",
      N_fertilizer = 45 * 46 / 100,
      P_fertilizer = 0,
      K_fertilizer = 0,
      fertilizer_dap = "0(20.7)",
      plot_area = 4.8,
      row_spacing = 60,
      plant_spacing = 20,
      fertilizer_type = "urea",
      irrigated = TRUE,
      irrigation_number = 1L,
      adm1 = "Telangana",
      adm2 = "Hyderabad",
      location = "ICRISAT Patancheru",
      country = "India",
      latitude = 17.51803, 
      longitude = 78.27904,
      trial_id = "2"
   )
   
   d <- carobiner::bindr(d1, d2)
   
   d$on_farm <- FALSE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$yield_part <- "aboveground biomass"
   d$yield_isfresh <- FALSE
   d$geo_from_source <- FALSE

   carobiner::write_files(path, meta, d)
   
}



