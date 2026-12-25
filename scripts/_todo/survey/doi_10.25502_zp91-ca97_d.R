# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap: number of the pheromone trap in the village

carob_script <- function(path) {

"
Dynamic of banana weevil in plantain farms in South West region of Cameroon

The overall objective of the project was to transfer and promote improved plantain production technologies to enhance and profitability of plantain production in PSMNR target villages around the MCNP, thereby improving the livelihood of involved farmers. A planning. The experiments were set up to evaluate in participatory manner the performance of cosmolure trap against banana weevils in the demonstration plots planted with improved varieties of plantain from IITA and FHIA.
"

issues <- "
	There is no yield; the only observation is the number of banana weevils per trap and month.
	The description mentions improved varieties, but the variety is not in the dataset.
	It is assumed that trap 4 and 5 in Woteva in 2017 are the earlier trap 1 and 2.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	There is one record per trap; the monthly counts (January 2015 to August 2017) are in the long table.
	Latitude and longitude are swapped in the file; this was corrected.
	From February 2017 (ID 373) the coordinates are those of other traps, often in other villages; they were not used.
	Coordinates are those that were most common for each trap before February 2017.
	From February 2017 the traps are numbered per cluster; these numbers were changed back to those per village.
	Bomana has two rows for trap 2 per date from July 2015 to January 2017; the second was taken to be trap 3.
	Not processed: Name, which is empty.
"

	uri <- "doi:10.25502/zp91-ca97/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Plantain Production and Capacity Building for PSMNR Target Villages around Mount Cameroon National Park",
		design = "monthly counts of banana weevils in pheromone traps in plantain demonstration plots in 5 villages",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "banana-weevil-dynamic-_psmnr-project.csv"]
	r <- read.csv(f)

	village <- trimws(r$Village)
	trap <- r$Trap
	late <- r$ID >= 373
	# numbering per cluster in 2017
	i <- late & village %in% c("KOTTO 2", "WOTEVA")
	trap[i] <- trap[i] - 3
	i <- late & village == "KOTTO 1"
	trap[i] <- trap[i] - 5
	trap[i & is.na(trap)] <- 3
	# the second row of trap 2 on a date
	i <- village == "BOMANA" & trap == 2 & duplicated(paste(village, trap, r$Evaluation_Date))
	trap[i] <- 3

	# the most common coordinates before ID 373
	d <- data.frame(
		location = c("Bwassa", "Bwassa", "Bwassa", "Woteva", "Woteva", "Woteva", "Bomana", "Bomana", "Bomana",
			"Kotto 1", "Kotto 1", "Kotto 1", "Kotto 2", "Kotto 2"),
		trap = c(1:3, 1:3, 1:3, 1:3, 1:2),
		latitude = c(4.11285, 4.11492, 4.11567, 4.22744, 4.22654, 4.21345, 4.28458, 4.28311, 4.28311,
			4.35240, 4.34303, 4.33889, 4.32251, 4.31560),
		longitude = c(9.20533, 9.21142, 9.21515, 9.28300, 9.28290, 9.28640, 9.05613, 9.06444, 9.06444,
			9.07484, 9.07450, 9.08306, 9.06390, 9.06125),
		elevation = c(855, 822, 800, 858, 823, 721, 504, 574, 574, 451, 531, 562, 541, 546)
	)
	d$record_id <- 1:nrow(d)
	d$plot_id <- paste(d$location, d$trap, sep = "_")
	d$country <- "Cameroon"
	d$adm1 <- "Sud-Ouest"
	d$geo_from_source <- TRUE
	d$date <- "2015;2016;2017"
	d$crop <- "plantain"
	d$yield_part <- "fruit"
	d$stress <- "pests"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	dd <- data.frame(
		record_id = d$record_id[match(paste(village, trap, sep = "_"), toupper(d$plot_id))],
		date = as.character(as.Date(trimws(r$Evaluation_Date), "%d/%m/%Y")),
		season = c("Dry" = "dry", "Rainy" = "wet")[trimws(r$Season)],
		pest_species = "Cosmopolites sordidus",
		pest_incidence = r$weevil_month
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
