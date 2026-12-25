# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# dehaulming_date: date when the haulms were removed.
# plant_survival: planted cuttings that were alive at harvest (%).
# yield_seed: yield of tubers of seed size, 20 mm or larger (kg/ha).

carob_script <- function(path) {

"Dataset for: Data production of seed from cuttings 2019

Data production of seed from cuttings 2019.
This estudy was evaluated  in 9 districts of Uganda (Bugizardi, Kabale, Kanungu, Kapchorwa, Kazardi, Kisoro, Kween, Mbale and Rubanda ) in two varieties (Kachpot1  and Victoria)."

	issues <- "
	The size of the beds is not reported. Yield is based on an assumed density of 44444 plants/ha (derived from the file).
	Yields from beds with few plants are not reliable. One bed had a single plant.
	The planting rows and spacing, fertilizer and irrigation are not reported.
	"

	notes <- "
	Each record is one bed planted with rooted apical cuttings, in 2019A.
	Most of the 41 seed businesses grew both varieties. They are used as trials.
	The yield in the file (Tons/ha) is the weight per surviving plant times 44444 plants/ha.
	Here it is multiplied by the survival rate, so that it is the yield of the area that was planted.
	Yield is zero for the 12 beds in which no plant survived.
	KaZARDI and BugiZARDI in the District column are research stations.
	Districts are as in GADM: Rubanda and Kween are in adm2, in the former districts Kabale and Kapchorwa.
	NOT PROCESSED
	The number and weight of tubers in five size classes. Only the totals below and above 20 mm are used.
	Off Type (names of varieties, not explained) and the number of rows in a bed.
	Sheet1 to Sheet4 and Sheet8 (summaries of the same data).
	"

	uri <- "doi:10.21223/NHADZO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Beds of two varieties at 41 seed businesses, not randomized",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_seed;tuber_density;plant_survival",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 4
	)

	f <- ff[basename(ff) == "Data_production_of_seed_out_of_cuttings_2019_A1.xlsx"]
	r <- carobiner::read.excel(f, sheet="RAC 2019A", na=c("", "NA"))
	names(r) <- gsub("\\s+", " ", trimws(names(r)))

	# plants/ha, from Tons/ha divided by the average weight per plant
	density <- 44444.4

	planted <- r$`# cuttings planted`

	d <- data.frame(
		district = r$District,
		subcounty = r$`Sub-county`,
		trial_id = r$`Name of the seed business`,
		plot_id = paste(r$`Plot No`, r$`Bed No`, sep="_"),
		country = "Uganda",
		location = r$Village,
		crop = "potato",
		season = "first",
		variety = trimws(r$`Variety planted`),
		on_farm = r$`Seed business type (individual, group, government)` == "Individual",
		is_survey = FALSE,
		farmer_gender = c(M="male", F="female", Research=NA)[r$`Gender (M, F, Research)`],
		planting_date = as.character(as.Date(r$`Date of planting`)),
		dehaulming_date = as.character(as.Date(r$`Date of dehaulming`)),
		harvest_date = as.character(as.Date(r$`Date of harvesting`)),
		planting_method = "transplanting",
		seed_source = r$`Supplier of rooted apical cuttings`,
		plant_density = density,
		plant_survival = 100 * r$`# cuttings harvested` / planted,
		yield = r$`Total weight tubers / bed (Kg)` / planted * density,
		yield_seed = r$`Total weight tubers ≥ 20mm / bed (Kg)` / planted * density,
		tuber_density = r$`Total # tubers / bed` / planted * density,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA)
	)
	d$treatment <- d$variety
	d$location[d$district == "KaZARDI"] <- "Kachwekano"
	d$location[d$district == "BugiZARDI"] <- "Buginyanya"

	# Centroids of sub-counties, or of the county if the sub-county is not in GADM.
	geo <- data.frame(
		district = c(rep("Kabale", 2), rep("Rubanda", 5), rep("Kisoro", 3), rep("Kanungu", 2), "Mbale", rep("Kapchorwa", 3), rep("Kween", 2), "KaZARDI", "BugiZARDI"),
		subcounty = c("Kamuganguzi", "Maziba", "Hamurwa", "Nyamweru", "Bubare", "Muko", "Ikumba", "Bukimbiri", "Nyakabande", "Chahi", "Rugyeyo", "Rutenga", "Wanale", "Kapchesombe", "Kaptoyoy", "Kapteret", "Benet", "Moyok", NA, "Masiira"),
		adm1 = c(rep("Kabale", 7), rep("Kisoro", 3), rep("Kanungu", 2), "Mbale", rep("Kapchorwa", 5), "Kabale", "Sironko"),
		adm2 = c(rep("Ndorwa", 2), rep("Rubanda", 5), rep("Kisoro", 3), rep("Kinkiizi", 2), "Bungokho", rep("Tingey", 3), rep("Kween", 2), "Ndorwa", "Bulambuli"),
		adm3 = c("Kamuganguzi", "Maziba", "Hamurwa", NA, "Bubaare", "Muko", "Ikumba", "Bukimbiri", "Nyakabande", "Chahi", "Rugyeyo", "Rutenga", "Wanale", NA, NA, NA, "Benet", NA, "Kitumba", "Masiira"),
		longitude = c(29.9878, 30.1366, 29.9166, 29.8883, 29.9477, 29.8203, 29.8169, 29.7514, 29.7263, 29.7300, 29.8374, 29.8253, 34.2486, rep(34.3961, 3), 34.5445, 34.5600, 29.942, 34.3894),
		latitude = c(-1.3681, -1.3031, -1.1150, -1.2088, -1.2045, -1.1985, -1.0782, -1.1792, -1.2565, -1.3123, -0.8875, -0.9941, 1.0472, rep(1.3312, 3), 1.2565, 1.3535, -1.254, 1.2815),
		geo_uncertainty = c(9200, 9400, 8500, 28300, 10100, 12200, 13300, 8100, 6800, 4500, 6000, 9900, 4200, rep(22600, 3), 17900, 29900, 5000, 3600),
		geo_from_source = FALSE,
		geo_source = c(rep("GADM 4.1", 18), "LLM memory", "GADM 4.1")
	)
	d <- merge(d, geo, by=c("district", "subcounty"), all.x=TRUE)
	d$district <- d$subcounty <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
