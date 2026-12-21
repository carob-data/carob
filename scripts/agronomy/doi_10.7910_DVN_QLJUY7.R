# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"This dataset is a result of a study that was carried out in nine on-farm sites of Central and Southern Malawi to understand and compare the effects of different cropping systems (conservation agriculture (CA) and conventional) on soil physical and chemical parameters and long-term maize productivity. Six experiments were established in each target community. Each experiment had three treatments at one farm and was treated as a replicate, plot sizes were 0.1 ha per treatment. The treatments were as follows:
1. Conventional control plot consisting of the traditional ridge and furrow land preparation planted with continuous monocrop maize (CPM). The residues were managed using methods commonly practiced in each extension planning area; i.e., the residues were incorporated into the ridges. Continuous monocrop maize was planted on the ridges.
2. CA plot with continuous monocrop maize (CAM) planted into the previous years’ ridges (where they still existed) or directly into the plot without previous ridge formation. Crop residues from the previous years’ harvests were retained as a surface mulch. Maize seeds were planted as sole crops in no-till methods using a pointed stick (dibble stick).
3. CA plot with maize intercropped with a legume [cowpea or pigeon pea or groundnut. Both crops were planted with the dibble stick into the previous years’ ridges (where they still existed) or directly into the plot without further ridging. Crop residues were retained as surface mulch as in treatment 2."
  
issues <- "
	Coordinates are assigned at adm2 (district) level rather than village (location) level.
"

notes <- "
	Biomassyield is less than Grain.yield in 294 rows and fresh vs dry is unstated; mapped to y_residue.
	planting_date, irrigation, and yield moisture are not reported in the dataset.
"

	uri <- "doi:10.7910/DVN/QLJUY7"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
 
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		project=NA,
		publication= "doi:10.1017/S0014479715000265",
		data_organization = "CIMMYT",
		data_type="on-farm experiment",
		carob_contributor="Fredy Chimire",
		carob_effort = NA,
		carob_date="2024-01-11",
		treatment_vars = "treatment",
		response_vars = "yield"
	)
  
  f <- ff[basename(ff) == "AR_MAL_CIMMYT_CAmother_onfarm_2020.csv"]
  
  # Select sheet with revised data from the excel file 
  r <- read.csv(f)
  
	d <- data.frame(
		harvest_date=as.character(r$Harvest.Year),
		crop=tolower(r$crop.grown),
		variety=trimws(r$Variety),
		plant_density=r$Plantpopulation,
		adm2=r$District,
		location=r$Village,
		treatment=r$Treat,
		# Biomassyield < Grain.yield in 294 rows (stover/residue); fresh vs dry unstated
		y_residue = r$Biomassyield, 
		yield = r$Grain.yield,
		trial_id = as.character(r$FarmerNo)
	)
	d$variety[d$variety == ""] <- NA
	d$crop <- gsub("groundnuts", "groundnut", d$crop)
	d$crop <- gsub("pigeonpea", "pigeon pea", d$crop)
  
	# see "dictionary_AR_MAL_CIMMYT_CAmother_onfarm_2020.csv"
	# NPK 23:21:0:4S and UREA (46%)
	r$Fertilization[r$Fertilization == "" | r$Fertilization == "0"] <- "0:0"
	fert <- strsplit(r$Fertilization, ":")
	fert <- data.frame(do.call(rbind, fert))
	fert <- sapply(fert, as.numeric)
	d$N_fertilizer <- fert[,1] * .23 + fert[,2] * .46 
	d$P_fertilizer <- fert[,1] * .21 / 2.29
	d$K_fertilizer <- 0	
	d$S_fertilizer <- fert[,1] * .04	
	
	d$fertilizer_type <- ifelse(fert[,1] > 0 & fert[,2] > 0, "NPS; urea",
	                     ifelse(fert[,1] > 0, "NPS",
	                     ifelse(fert[,2] > 0, "urea", "none")))
	
 
	d$country <- "Malawi"
	d$is_survey <- FALSE
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	
	# Gps was found at district level since the villages are not available at map
	# https://www.google.com/maps/search/balaka+malawi++lemu+gps+coordinates/@-14.9319518,34.9463051,17z?entry=ttu
	d$location <- gsub("machinga", "Machinga", d$location)
	
	geo <- data.frame(
		adm2 = c("Balaka", "Dowa", "Machinga", "Nkhotakota", "Salima", "Zomba"), 
		longitude = c(34.9511, 33.9329, 35.2963, 34.257, 34.4461, 35.3194), 
		latitude = c(-14.9318, -13.6279, -15.1775, -12.7037, -13.7114, -15.3737),
		geo_from_source = FALSE
	)

	d <- merge(d, geo, by="adm2", all.x=TRUE)
                         
	d$on_farm <- TRUE
	d$yield_isfresh <- NA

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}

