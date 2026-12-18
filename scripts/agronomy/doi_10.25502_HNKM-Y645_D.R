# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The project proposes to use win-win public-private partnership approaches to disseminate improved legume seeds and complementary crop management practices developed under PARTI collaboration over the past six years. Through PARTI partnerships, 5 varieties of soybean were released. Most of the varieties are drought tolerant, resistant to endemic pests and diseases, have end-user preferred traits, and show significant increases in yields on farmers’ fields."
  
issues <- "
	P_fertilizer is mapped from raw column pH_value; confirm in raw data that it contains kg P/ha and not soil pH.
"

	uri <- "doi:10.25502/HNKM-Y645/D"
	group <- "agronomy"
	ff	 <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="N2Africa", 
		publication= NA, 
		data_organization = "IITA;ICRAF;WUR", 
		carob_contributor="Effie Ochieng'", 
		carob_effort = NA,
		carob_date="2023-07-12",
		data_type="on-farm experiment",
		response_vars= "yield",
		treatment_vars="N_fertilizer;P_fertilizer;inoculated",				
		notes = NA
	)

	f <- ff[grep("Canon.data.csv", basename(ff), ignore.case=TRUE)]
	r1 <- read.csv(f)
	f <- ff[grep("Biomass.Analysis.csv", basename(ff), ignore.case=TRUE)]
	r2 <- read.csv(f)
		
	## note that P-fertilizer was labeled as pH_value
	d1 <- data.frame(
		country = r1$Country,
		location = r1$Loc,
		treatment = r1$Treatment,
		variety = r1$Variety,
		P_fertilizer = r1$pH_value,
		N_fertilizer = r1$Nitrogen,
		rep = r1$Rep,
		yield = r1$Yld_FW_kg_ha,
		fwy_residue = r1$Harvested_Biomass_kg_ha,
		flowering_days = r1$Days_to_Flowering_R1,
		maturity_days = r1$Days_to_Full_Maturity_R8,
		harvest_days = r1$Days_to_Harvest,
		season = r1$Season,
		inoculated = r1$Inoculant == "Yes",
		seed_weight = 1000 * r1$Seed_Weiht_sqm_g / r1$Seeds_sqm, # for 1000 seeds
		plant_density = 10000 * r1$PLST, # to get plant population/ha
		plant_height = r1$Avg_plant_height_cm, # EGB: correcting back to cm
		trial_id = paste(r1$Loc, r1$Season, sep = "_")
	)
	d1$harvest_days[d1$harvest_days == 0] <- NA
	
	# second data set
	## note that P-fertilizer was labeled as pH_value
	d2 <- data.frame(
		country = r2$Country,
		location = r2$Loc,
		treatment = r2$Treatment,
		variety = r2$Variety,
		P_fertilizer = r2$pH_value,
		N_fertilizer = r2$Nitrogen,
		rep = r2$Rep,
		yield = r2$Yld_FW_kg_ha,
		fwy_residue = r2$Harvested_Biomass_kg_ha,
		nodule_weight = r2$NOD_WT,
		season = r2$Season,
		plant_density = 10000 * r2$PLST,
		trial_id = paste(r2$Loc, r2$Season, sep = "_"),
		inoculated = grepl("Inoc", r2$Treatment)
	)

	dd <- carobiner::bindr(d1, d2)
	
	# Loc holds research stations and towns, not GADM admin units
	geo <- data.frame(
		country = c("Malawi", "Mozambique", "Mozambique", "Zambia", "Zambia", "Malawi", "Mozambique"), 
		location = c("Bvumbwe", "Angonia", "Ruace", "Chipata", "Lusaka", "Chitedze", "Namarripe"), 
		longitude = c(35.0267, 34.1445, 36.7011, 32.6458, 29.3143, 33.6538, 38.92), 
		latitude = c(-15.9428, -14.7690, -15.1963, -13.6391, -15.3066, -13.9788, -15.23056),
		geo_from_source = FALSE
	)
	
	dd <- merge(dd, geo, by = c("country", "location"), all.x = TRUE, sort = FALSE)
	
	#start and end date info obtained from the dictonary 
	dd$planting_date <- ifelse(dd$season =="Y1617S", "2016", "2017")
	dd$harvest_date	 <- ifelse(dd$season =="Y1617S", "2017", "2018")
	dd$yield_part <- "seed"
	dd$on_farm <- TRUE
	dd$is_survey <- FALSE
	dd$crop <- "soybean"
	dd$K_fertilizer <- 0

	#what is the nodule_weight unit you are using? 
	# efyrouwa: nodule weight here is dry weight in milligrams 
	# RH miligram per ?. We need to express it per unit area
	
	# EGB:
	# Removing 1 single observation without yield...
	dd <- dd[!is.na(dd$yield), ]
	

	dd$irrigated <- NA
	
	dd$yield_isfresh <- as.numeric(NA) #needs to be checked
	dd$yield_moisture <- as.numeric(NA) #needs to be checked

	carobiner::write_files(meta, dd, path=path, issues=issues)

}
	
	 
