# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"Characterising soils of the maize belt in Nigeria to determine limiting nutrients based on which new fertilizer formulations are developed that are tested on farmer's fields in validation trials in a large number of locations against the commonly used NPK 15-15-15 fertilizer"
  
issues <- "
	The yields in the file are cob weight. They are multiplied by 0.8, the mean shelling rate in the project reports, to get grain. The rate of each plot is not used.
"

notes <- "
	Converted B_fertilizer from B2O3 to elemental B (divided by 3.22).
	Removed non-standard season = '2017' (year is already recorded in planting_date and harvest_date).
	Yield moisture and yield_isfresh are not reported in the dataset.
	yield is from tyld, the weight of the cobs harvested from the plot. yield_adj is from ayld, the mean cob weight times 53,333 cobs per ha (a full stand).
	plants_lost is not computed, because the adjustment is for the number of cobs, not of plants.
	The mean grain moisture was 9.4% in the summary report (vt_summary-report.pdf).
	duplicate_in: the 1000 records of teams BUK1, BUK2 and BUK3 are also in doi:10.25502/RGB5-GA15/D, that does not have the coordinates of the fields.
"

	uri <- "doi:10.25502/pakr-y904/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	 
	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		publication=NA,
		data_organization = "IITA",
		carob_contributor="Cedric Ngakou",
		carob_effort = NA,
		carob_date="2023-04-10",
		data_type="experiment",
		project=NA ,
		related_to = "overlaps:doi_10.25502_RGB5-GA15_D",
		response_vars= "yield",
		treatment_vars="N_fertilizer;P_fertilizer;K_fertilizer;Zn_fertilizer;S_fertilizer"
	)
  
	
	f <- ff[grep("^OCP_Yld.*covariates_complete.csv", basename(ff), ignore.case=TRUE)] 
	
	# read the dataset
	r <- read.csv(f)
	# the fields of these teams are also in RGB5-GA15
	buk <- r$team %in% c("BUK1", "BUK2", "BUK3")
	
	# process file(s)
	d <- data.frame(
		adm1 = r$state, 
		adm2 = r$lga, 
		rep = r$sid,
		latitude = r$lat, 
		longitude = r$lon,
		treatment = r$trt,
		yield = r$tyld * 0.8, # cobs to grain
		yield_adj = r$ayld * 0.8,
		soil_pH = r$PH,
		soil_sand = r$SND,
		soil_SOC = r$SOC
	)

	d$plant_spacing <- 25 # get from VT protocol OCP Project Document 
	d$row_spacing <- 75	 # get from VT protocol OCP Project Document
	d$geo_from_source <- TRUE
	
	d$country <- "Nigeria"
	d$crop <- "maize"
	d$yield_part <- "grain"	
	d$variety <- "Sammaz 15" # get from VT protocol OCP Project Document
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	# see annex 2 pdf

	# NPK Apply	15-15-15 means 15% N, 15% P2O5, 15% K2O
	#OCPF1	(N) : 11% (P2O5): 21% (k2O): 22% S: 5%	Zn: 1% B2O3: 0.8%
	#OCPF2 (N) : 14% (P205): 31% (k2O): 0%	 S: 9%	Zn: 0.9% B2O3: 1%
	
	# RH each product was appliet at 150 kg/ha 
	# in addition: 100 kg urea
	d$N_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 11,
					ifelse(d$treatment == "OCPF2", 14, 15)) * 1.50 + 100 * 0.46)
		
	d$P_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 21,
					ifelse(d$treatment == "OCPF2", 31, 15))) * 1.50 / 2.29

	d$K_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 22,
					ifelse(d$treatment == "OCPF2", 0, 15))) * 1.50 / 1.2051
	
	d$Zn_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 1,
					ifelse(d$treatment == "OCPF2", 0.9, 0))) * 1.50
	
	d$S_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 5,
					ifelse(d$treatment == "OCPF2", 9, 0))) * 1.50

	d$B_fertilizer <- ifelse(d$treatment == "Control", 0, 
					ifelse(d$treatment == "OCPF1", 0.8,
					ifelse(d$treatment == "OCPF2", 1, 0))) * 1.50 / 3.22


	# planting dates from VT protocol pdf

	d$planting_date <- "2017-04"  # april/may
	i <- !(d$adm1 %in% c("Nassarawa", "Plateau", "Taraba"))
	d$planting_date[i] <- "2017-06"
	d$harvest_date <- "2017-11-01"

	field <- paste(d$longitude, d$latitude)
	d$trial_id[!buk] <- as.character(as.integer(as.factor(field[!buk])))
	d$trial_id[buk] <- paste0("BUK_", as.integer(as.factor(field[buk])))

	d$yield <- as.numeric(d$yield)
	d$soil_SOC <- d$soil_SOC / 10

	# found by team, treatment, and yield (tyld)
	d$duplicate_in <- ifelse(buk, "doi_10.25502_RGB5-GA15_D", NA)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
	
}

