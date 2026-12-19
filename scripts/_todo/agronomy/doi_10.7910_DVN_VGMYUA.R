# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Replication Data for: Selection of rice (Oryza sativa L.) genebank accessions based on response to multiple drought types and diseases, multilocation testing, and determination of breeding values

Although multi-location testing is rarely used to assess potential donor lines/landraces, it may improve the rigor of pinpointing the most promising stress-tolerant accessions. Furthermore, consideration of additional traits such as disease resistance and agronomic traits may reduce the amount of further improvement required after crossing landraces with an elite line. This study was conducted to address these factors that affect the efficiency and effectiveness of using rice (Oryza sativa L.) landraces as stress tolerance donors. We conducted a series of drought donor screenings starting with six separate batches of ∼100 accessions (one batch per year) at the International Rice Research Institute, Philippines, that were evaluated under reproductive stage lowland and upland drought, seedling stage upland drought, lowland well-watered conditions, and in response to bacterial blight and blast, followed by multi-location testing across 11 drought-prone sites in India, Bangladesh, and Nepal. The selected lines from all batches were then evaluated together under the three types of drought and in a natural blast nursery in India. Genome-wide association study was conducted on yield data from the ∼100 selections per year with available sequence data. Total genetic values and genomically estimated breeding values were determined, and example target yield and agronomic values were used to calculate selection index values for each accession. This dataset could be used by any breeding program by adjusting the target agronomic values based on the specific aims of individual breeding programs in order to identify donors for drought tolerance while taking into account the needs of the targeted market segment.
"

	issues <- "
	GY and Biomass treated as g/m2 (x 10 -> kg/ha); confirm units in publication.
	PlantHt contains extreme values up to 1888 cm (likely raw-data typos); kept as recorded.
"

	notes <- "
	Multilocation rice drought-donor screening trials at IRRI and 12 sites across India, Bangladesh, and Nepal.
	Sheet read with col_types = \"text\" to recover integer Rep values (1-3); \"NF\"/\"Missing\" read as NA; season year used as planting_date.
	Station coordinates assigned via gazetteer (geo_from_source = FALSE).
	MISSING
	N/P/K fertilizer rates, exact planting/harvest dates, and yield moisture not reported.
	NOT PROCESSED
	Disease SES scores (blast and bacterial blight races in compiled disease sheet).
"

	uri <- "doi:10.7910/DVN/VGMYUA"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI; NARC; NRRI; BAUB; RCER; IIRR; BRRI; ICAR-NEH; IGKV; BHU; CIRAD",
		publication = "doi:10.1002/csc2.70332",
		project = NA,
		design = "multilocation drought and disease donor screening",
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;plant_height;flowering_days;harvest_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Drought Donors MASTER all 3 sets agronomic 04072025.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Drought Donors MASTER", col_types = "text", na = c("", "NF", "Missing", "NA"))

	seas <- as.character(r$Season)
	d <- data.frame(
		season = ifelse(grepl("WS", seas), "wet", ifelse(grepl("DS", seas), "dry", NA)),
		season_raw = seas,
		site = trimws(r$Site),
		treatment = trimws(r$Trt),
		rep = as.integer(r$Rep),
		plot_id = as.character(r$Plot),
		variety = trimws(r$Genotype),
		variety_code = trimws(r[["IRGC #"]]),
		plant_height = as.numeric(r$PlantHt),
		flowering_days = as.numeric(r$DTF),
		# GY and Biomass appear to be g/m2
		yield = as.numeric(r$GY) * 10,
		harvest_index = as.numeric(r$HI) * 100,
		dmy_total = as.numeric(r$Biomass) * 10,
		crop = "rice",
		yield_part = "grain"
	)

	d$stress <- ifelse(d$treatment == "WW Lowland", "none", "drought")
	d$flooded <- grepl("Lowland", d$treatment)
	d$irrigated <- grepl("Lowland", d$treatment)
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	geo <- data.frame(
		site = c("IRRI", "BAU,Sabour", "BHU, Varanasi", "BRRI, Rajshahi",
			"CRURRS, Hazaribag", "DRR,Hyderabad", "IIRR,Hyderabad",
			"ICAR, Patna", "ICAR, Tripura", "IGKV, Raipur",
			"Nepalgunj", "NRRI, Cuttack", "NRRP, Hardinath"),
		country = c("Philippines", "India", "India", "Bangladesh",
			"India", "India", "India",
			"India", "India", "India",
			"Nepal", "India", "Nepal"),
		location = c("Los Baños", "Sabour", "Varanasi", "Rajshahi",
			"Hazaribagh", "Hyderabad", "Hyderabad",
			"Patna", "Lembucherra", "Raipur",
			"Nepalgunj", "Cuttack", "Hardinath"),
		latitude = c(14.167, 25.242, 25.268, 24.375,
			24.010, 17.320, 17.320,
			25.595, 23.907, 21.236,
			28.050, 20.454, 26.806),
		longitude = c(121.255, 87.043, 82.991, 88.613,
			85.353, 78.394, 78.394,
			85.090, 91.310, 81.701,
			81.617, 85.933, 85.973)
	)
	d <- merge(d, geo, by = "site", all.x = TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$trial_id <- paste(d$site, d$season_raw, d$treatment, sep = "_")
	# Season year as planting_date when full date is not given
	d$planting_date <- gsub("[^0-9]", "", d$season_raw)
	d$season_raw <- NULL

	d$site <- NULL
	d$variety_code[d$variety_code == ""] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
