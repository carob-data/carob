# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"Small land holdings are among the main constraints for smallholders to produce enough food and feed to meet household demands. During the main cropping season, when all the land is covered by stable crops, feed is critically in short supply. Africa RISING’s diagnostic surveys showed that during such times weeds growing with faba bean crop are used as important feed resource by farmers in Ethiopia. Farmers leave the weed to grow with the faba bean until a certain stage, which is against the recommended agronomic practice through the extension system. A series of experiments were conducted to explore the rationale behind farmers preference, involving three faba bean production practices: 1) the traditional management practice (where weeds are used as forage), 2) improved practice (where weeds are frequently removed from faba bean plots) and 3) intercropping faba bean with fodder oat. The dataset contains the grain yield, straw yield, forage yield and gross income from the different practices and faba bean varieties in the Lemo district of Africa RISING site."
  
issues <- "
	DAP at 100 kg/ha is mentioned in project documentation but not in the data file, so fertilizer rates were not written.
	crop_price is derived as Gross Return (ETB/ha) / Grain Yield (kg/ha), which includes straw and forage returns on rows with non-zero forage yield.
"

notes <- "
	Lemo (Limu) woreda, Hadiya zone geocoded from GADM 4.1 adm3 centroid (7.5336 N, 37.8478 E, uncertainty 18,146 m).
	High faba bean yields (up to 8,719 kg/ha) are consistent with Gross Return in data.xlsx and kept as reported.
	yield_part set to \"seed\" for faba bean and \"aboveground biomass\" for fodder oats.
	harvest_date, yield_moisture, and irrigated are not reported in the dataset.
"

   uri <- "doi:10.7910/DVN/JAOXFJ"
   group <- "agronomy" 
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1, 
      data_organization = "ILRI", 
      publication = NA,
      project ="AfricaRISING", 
      data_type = "experiment",
      response_vars = "yield;fwy_total",
      treatment_vars = "variety;intercrops;weeding_times", 
      carob_contributor = "Cedric Ngakou", 
      carob_effort = NA,
      carob_date = "2024-10-14"
   )
   
   f <- ff[basename(ff)=="data.xlsx"]
   
   r <- carobiner::read.excel(f)
   
   ### faba bean yield
   r1 <- r[r$`Management practice`!= "Traditional",]
   d1 <- data.frame(
      treatment= ifelse(r1$`Management practice` == "Improved", "two late weedings",
                        "two late weedings + intercrop"),
      variety= r1$`Faba bean Variety`,
      planting_date= as.character(r1$Year + 2014),
      farmer_gender= r1$`Gender of HH`,
      yield= r1$`Grain Yield (t/ha)` * 1000,
      fwy_residue= r1$`Straw Yield (t/ha)` * 1000,
      weed_biomass = r1$`Forage Yield (t/ha)` * 1000,
      crop_price= r1$`Gross Return (ETB/ha)`,
      crop="faba bean",
      yield_part="seed",
      currency= "ETB",
      intercrops= ifelse(r1$`Management practice` == "Intercropped", "oats", "none"),
      weeding_times= 2L,
      weeding_done= TRUE 
   )
   d1$weed_biomass[d1$intercrops == "oats"] <- NA
   d1$crop_price <- d1$crop_price/d1$yield ### ETB/kg
   
   ### oats yield
   r2 <- r[r$`Management practice` == "Intercropped", ]
   d2 <- data.frame(
      treatment= "two late weedings + intercrop",
      planting_date= as.character(r2$Year + 2014),
      farmer_gender= r2$`Gender of HH`,
      fwy_total = r2$`Forage Yield (t/ha)` * 1000,
      crop="oats",
      yield_part="aboveground biomass",
      intercrops= "faba bean",
      weeding_times= 2L,
      weeding_done= TRUE 
   )
   
   ### weed biomass
   r3 <- r[r$`Management practice` == "Traditional", ]
   d3 <- data.frame(
      treatment= "one late weeding",
      planting_date= as.character(r3$Year + 2014),
      farmer_gender= r3$`Gender of HH`,
      variety= r3$`Faba bean Variety`,
      crop= "faba bean",
      yield_part= "seed",
      intercrops= "none",
      yield= r3$`Grain Yield (t/ha)` * 1000,
      fwy_residue= r3$`Straw Yield (t/ha)` * 1000,
      weed_biomass = r3$`Forage Yield (t/ha)` * 1000,
      weeding_times= 1L,
      weeding_done= TRUE,
      crop_price= r3$`Gross Return (ETB/ha)`,
      currency= "ETB"
   )
   d3$crop_price <- d3$crop_price/d3$yield ### ETB/kg 
   
   d <- carobiner::bindr(d1, d2, d3)
   d$country <- "Ethiopia"
   d$adm1 <- "Southern Nations, Nationalities"
   d$adm2 <- "Hadiya"
   d$adm3 <- "Limu"
   d$location <- "Lemo"
   d$trial_id <- d$planting_date
   d$row_spacing <- 40
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$latitude <- 7.5336
   d$longitude <- 37.8478
   d$geo_uncertainty <- 18146
   d$geo_source <- "GADM 4.1, adm3"
   d$geo_from_source <- FALSE

   carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


