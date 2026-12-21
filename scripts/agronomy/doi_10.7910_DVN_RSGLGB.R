# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"This study contains data originating from on-farm trials that were conducted to test and demonstrate the crop yield and economic benefits derived from manual and animal traction conservation agriculture (CA) systems on smallholder farms where the ridge and furrow tillage system is the traditional practice. The farm trials were conducted at six farms in Chipata, Lundazi, and Sinda districts of the eastern province of Zambia. At each site, the trials were replicated four times and had two general treatment sets:1) manual CA; and 2) animal traction CA.

The manual CA system trial consisted of three treatments and these treatments were compared with conventional ridge and furrow practice at each farmer's field. The four treatments including control were:

Conventional ridge and furrow with continuous sole maize (CRF);
  No-tillage / Dibblestick CA system with continuous sole maize;
  Dibblestick CA system with maize intercropped with cowpea;
  Dibblestick CA with maize rotated with legumes

The animal traction CA system consisted of two treatments that were compared with a conventional ridge and furrow practice at each farmer's field. The three treatments including control were:

Conventional ridge and furrow with continuous sole maize (CRF);
  Animal traction (AT) ripline seeding with continuous sole maize;
  Animal traction (AT) ripline seeding with maize rotated with legumes"

notes <- "
	Mapped control to ridge tillage / manual planting, DS (dibble stick) to land_prep_method = 'none' / planting_method = 'dibbling', Ripper to 'ripping' / 'direct seeding', and Direct seeder to 'none' / 'direct seeding'; extracted intercrops and crop_rotation from treatment descriptions.
	Yield moisture and yield_isfresh are not reported in the dataset.
"

  
  uri <- "doi:10.7910/DVN/RSGLGB"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
 
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
    project=NA,
    publication= "doi:10.1017/S1742170517000606",
    data_organization = "CIMMYT;ZARI",
    data_type="experiment",
    carob_contributor="Fredy Chimire",
    carob_effort = NA,
    carob_date="2024-01-16",
	response_vars = "yield",
	treatment_vars = "land_prep_method;planting_method;intercrops;crop_rotation"
  )
    
	f <- ff[basename(ff) == "AR_ZAM_CIMMYT_CAmother_onfarm_2021.csv"]
  
  # Select sheet with revised data from the excel file 
	r <- read.csv(f)
  
	d <- data.frame(
		country= r$Country,
		harvest_date=r$Year,
		rep= r$Rep, 
		crop= r$Cropgrown, 
		treatment= r$Description,
		adm2=r$District,
		location=r$Camp,
		dmy_total = 
		r$Biomassyield, 
		yield = r$Grainyield,
		trial_id = as.character(r$Farmerno),
		planting_date = "2021"
	)
  
	# see "dictionary_AR_ZAM_CIMMYT_CAmother_onfarm_2021.csv"
	# compound D (10:20:10) and Urea (46N)
	fert <- strsplit(r$Fertilizerrate, ":")
	fert <- data.frame(do.call(rbind, fert))
	fert <- sapply(fert, as.numeric)
	d$N_fertilizer <- fert[,1] * .10 + fert[,2] * .46 
	d$P_fertilizer <- fert[,1] * .20 / 2.29
	d$K_fertilizer <- fert[,1] * .10 / 1.2051
	d$fertilizer_type <- ifelse(fert[, 1] > 0 & fert[, 2] > 0, "D-compound;urea",
		ifelse(fert[, 1] > 0, "D-compound",
		ifelse(fert[, 2] > 0, "urea", "none")))

	d$crop <- tolower(d$crop)
	d$land_prep_method <- "none"
	d$land_prep_method[grepl("^control$", d$treatment, ignore.case = TRUE)] <- "ridge tillage"
	d$land_prep_method[grepl("Ripper", d$treatment)] <- "ripping"

	d$planting_method <- "direct seeding"
	d$planting_method[grepl("^control$", d$treatment, ignore.case = TRUE)] <- "manual"
	d$planting_method[grepl("^DS,", d$treatment)] <- "dibbling"

	d$intercrops <- ifelse(grepl("maize/cowpea", d$treatment),
		ifelse(d$crop == "maize", "cowpea", "maize"), "none")
	d$crop_rotation <- ifelse(grepl("cowpea.*rotation", d$treatment), "maize;cowpea",
		ifelse(grepl("soybean.*rotation", d$treatment), "maize;soybean", "none"))

	d$is_survey <- FALSE
	d$on_farm <- TRUE

	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")

	d$harvest_date <- as.character(d$harvest_date)
	d$adm2 <- gsub("Chiapata", "Chipata", d$adm2)

	geo <- data.frame(
		adm2 = c("Chipata", "Lundazi", "Sinda"),
		longitude = c(32.65, 32.75, 32.012),
		latitude = c(-14.017, -12.5, -14.187),
		geo_from_source = FALSE
	)

	d <- merge(d, geo, by="adm2", all.x=TRUE)

	d$irrigated <- FALSE

	carobiner::write_files(meta, d, path=path, notes=notes)
}

