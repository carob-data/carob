# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none


carob_script <- function(path) {

"
Replication Data for: Selection of rice (Oryza sativa L.) genebank accessions based on response to multiple drought types and diseases, multilocation testing, and determination of breeding values

Although multi-location testing is rarely used to assess potential donor lines/landraces, it may improve the rigor of pinpointing the most promising stress-tolerant accessions. Furthermore, consideration of additional traits such as disease resistance and agronomic traits may reduce the amount of further improvement required after crossing landraces with an elite line. This study was conducted to address these factors that affect the efficiency and effectiveness of using rice (Oryza sativa L.) landraces as stress tolerance donors. We conducted a series of drought donor screenings starting with six separate batches of ∼100 accessions (one batch per year) at the International Rice Research Institute, Philippines, that were evaluated under reproductive stage lowland and upland drought, seedling stage upland drought, lowland well-watered conditions, and in response to bacterial blight and blast, followed by multi-location testing across 11 drought-prone sites in India, Bangladesh, and Nepal. The selected lines from all batches were then evaluated together under the three types of drought and in a natural blast nursery in India. Genome-wide association study was conducted on yield data from the ∼100 selections per year with available sequence data. Total genetic values and genomically estimated breeding values were determined, and example target yield and agronomic values were used to calculate selection index values for each accession. This dataset could be used by any breeding program by adjusting the target agronomic values based on the specific aims of individual breeding programs in order to identify donors for drought tolerance while taking into account the needs of the targeted market segment.
"

issues <- "
	IRRI 2019DS set 1 has each plot twice as RS Lowland; the first record is taken as well-watered (see the script).
	Zero yield and zero biomass in IRRI 2019DS and 2021WS upland trials may be plots that were not harvested.
	At IRRI, Set 1 has no replicate numbers (only blocks).
	The paper could not be read; fertilizer, irrigation and exact dates are not known.
"

notes <- "
	Rice genebank accessions under well-watered conditions and three types of drought, 2014 to 2021.
	Trials are at IRRI and at 12 sites in India, Bangladesh and Nepal.
	Biomass is straw: harvest index in the data is yield / (yield + biomass).
	The harvest index of BHU Varanasi 2018 is ten times too low in the data and is recalculated.
	Plant heights of 0 and above 280 cm (8 records) are set to NA.
	Flowering at 15 to 30 and above 190 days (5 records) is set to NA.
	IRRI 2014DS plot 19 (14.8 t/ha under drought, trial mean 1.5) is set to NA.
	Zero yields are kept as crop failure.
	The set (group of accessions) is in trial_id, as plot numbers are repeated between sets.
	Some sites give only the year; the season is NA for these.
	Has no trials in common with doi:10.7910/DVN/29135 (2006 to 2009), but shares some accessions.
	Missing: fertilizer, planting and harvest dates (only the year), and the moisture of the yield.
	NOT PROCESSED: disease scores per accession (blast and bacterial blight), which are not linked to the plots.
"

	uri <- "doi:10.7910/DVN/VGMYUA"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;NARC;NRRI;BAUB;RCER;IIRR;BRRI;ICAR-NEH;IGKV;BHU;CIRAD",
		publication = "doi:10.1002/csc2.70332",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress;drought_stress",
		response_vars = "yield;plant_height;flowering_days;harvest_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "Drought Donors MASTER all 3 sets agronomic 04072025.xlsx"]

	r <- carobiner::read.excel(f, sheet="Drought Donors MASTER", col_types="text", na=c("", "NF", "Missing", "NA"))

	d <- data.frame(
		site = trimws(r$Site),
		treatment = trimws(r$Trt),
		season = ifelse(grepl("WS", r$Season), "wet", ifelse(grepl("DS", r$Season), "dry", NA)),
		planting_date = substr(r$Season, 1, 4),
		rep = as.integer(r$Rep),
		block_id = r$Block,
		plot_id = r$Plot,
		variety = trimws(r$Genotype),
		variety_code = trimws(r[["IRGC #"]]),
		plant_height = as.numeric(r$PlantHt),
		flowering_days = as.numeric(r$DTF),
		# g/m2 to kg/ha
		yield = as.numeric(r$GY) * 10,
		dmy_residue = as.numeric(r$Biomass) * 10,
		harvest_index = as.numeric(r$HI) * 100
	)

	# IRRI 2019DS, set 1: the first record of each plot has a mean yield of 3.4 t/ha, flowers at 82 days
	# and has a harvest index of 0.39; the second 0.6 t/ha and 0.13. In the same season the well-watered
	# trial of set 3 has 3.3 t/ha. Set 1 has no well-watered records in this season, unlike in 2015 to 2018.
	i <- r$Set == "1" & r$Season == "2019DS" & d$treatment == "RS Lowland" & !duplicated(r[, c("Set", "Season", "Site", "Trt", "Plot")])
	d$treatment[i] <- "WW Lowland"

	d$trial_id <- paste(d$site, r$Season, d$treatment, paste0("set", r$Set), sep="_")

	d$plant_height[which(d$plant_height == 0 | d$plant_height > 280)] <- NA
	d$flowering_days[which(d$flowering_days < 40 | d$flowering_days > 190)] <- NA
	d$harvest_index[which(d$yield > 14000)] <- NA
	# yield 39 and biomass 1320 g/m2 do not agree with the harvest index of 0.23
	d$harvest_index[d$site == "NRRP, Hardinath" & d$planting_date == "2018" & d$treatment == "RS Lowland" & d$plot_id == "17"] <- NA
	d$yield[which(d$yield > 14000)] <- NA
	i <- which(d$site == "BHU, Varanasi" & d$planting_date == "2018")
	d$harvest_index[i] <- 100 * d$yield[i] / (d$yield[i] + d$dmy_residue[i])

	conditions <- data.frame(
		treatment = c("WW Lowland", "RS Lowland", "VS Lowland", "RS Upland", "SS Upland"),
		stress = c("none", "drought", "drought", "drought", "drought"),
		drought_stress = c("none", "reproductive stage", "vegetative stage", "reproductive stage", "seedling stage"),
		flooded = c(TRUE, TRUE, TRUE, FALSE, FALSE)
	)
	d <- merge(d, conditions, by="treatment", all.x=TRUE)

	geo <- data.frame(
		site = c("IRRI", "BAU,Sabour", "BHU, Varanasi", "BRRI, Rajshahi", "CRURRS, Hazaribag", "DRR,Hyderabad",
			"IIRR,Hyderabad", "ICAR, Patna", "ICAR, Tripura", "IGKV, Raipur", "Nepalgunj", "NRRI, Cuttack", "NRRP, Hardinath"),
		country = c("Philippines", "India", "India", "Bangladesh", "India", "India",
			"India", "India", "India", "India", "Nepal", "India", "Nepal"),
		adm1 = c("Laguna", "Bihar", "Uttar Pradesh", "Rajshahi", "Jharkhand", "Telangana",
			"Telangana", "Bihar", "Tripura", "Chhattisgarh", NA, "Odisha", NA),
		location = c("IRRI, Los Banos", "Sabour", "Varanasi", "Rajshahi", "Hazaribagh", "Hyderabad",
			"Hyderabad", "Patna", "Lembucherra", "Raipur", "Nepalgunj", "Cuttack", "Hardinath"),
		latitude = c(14.1675, 25.242, 25.268, 24.375, 24.010, 17.320,
			17.320, 25.595, 23.907, 21.236, 28.050, 20.454, 26.806),
		longitude = c(121.2536, 87.043, 82.991, 88.613, 85.353, 78.394,
			78.394, 85.090, 91.310, 81.701, 81.617, 85.933, 85.973)
	)
	d <- merge(d, geo, by="site", all.x=TRUE)
	d$site <- NULL
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000

	# spelling variants of the same accession
	vars <- data.frame(
		variety = c("BPT-5204", "Camponi sml", "Da 28", "Da8", "Dhala shaita", "Dm 43", "Dnj 140", "IR87707-446-BBB",
			"Local check", "Ncs 237", "PSBRC 18", "PSBRC 68", "RTS4", "Serety", "Uri", "Vellai seenetti"),
		standard_name = c("BPT 5204", "Camponi Sml", "DA28", "Da 8", "Dhala Shaita", "DM 43", "DNJ 140", "IR87707-446-B-B-B",
			"Local Check", "NCS 237", "PSBRc18", "PSBRc68", "RTS 4", "SERETY", "URI", "Vellai Seenetti")
	)
	d <- merge(d, vars, by="variety", all.x=TRUE)
	d$variety <- ifelse(is.na(d$standard_name), d$variety, d$standard_name)
	d$standard_name <- NULL

	d$irrigated <- ifelse(d$flooded, TRUE, NA)
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
