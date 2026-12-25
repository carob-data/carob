# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Too little to use: six field plots (two treatments, three reps) with only nodule number and plant height.
# The chickpea and sorghum yields described in the abstract are not in the data; the variety is not known.

carob_script <- function(path) {

"Data on plant growth-promoting Amycolatopsis sp. in Chickpea and Sorghum for improving growth and yield

This data set contain replicated observations of promising Streptomyces isolates of (BCA-696) was evaluated for their biochemical traits such as production of siderophore, lipase, protease, cellulase, HCN, IAA, and β-1,3-glucanaseas per the protocols. Observations for production of siderophore, lipase, and protease were recorded on a 0–4 rating scale depending on the diameter of the halo zone formed around the culture. Observations of HCN were recorded on a 0–3 rating scale.The selected bacteria were also tested for their physiological traits such as tolerance to salinity, pH, temperature, and fungicides. The field trials were performed in 2012 Rabi (post-rainy) season at ICRISAT. The plot sizes of 4 × 3m ridges in a randomized complete block design (RCBD) were prepared and three replications per treatment were maintained. At 30 DAS, the growth parameters such as nodule number, root weight and shoot weight were recorded and at 60 DAS, plant height, leaf area, leaf weight, pod number, stem weight and root weight were recorded. At final harvest, the growth and yield parameters including the pod weight, seed weight, stover yield, grain yield and total dry matter were recorded. For sorghum, at 60 DAS, growth parameters including the plant height, leaf area, leaf weight, stem weight, root weight and total plant weight were recorded. During the final harvest, the yield parameters including the 1000 seed weight, grain yield, stover yield and total dry matter were recorded.        Experiment location on Google Map
"

issues <- "
	Abstract and paper describe chickpea and sorghum yields; the workbook does not have them.
"

notes <- "
	Field plots with the bacterium BCA-696 and an untreated control on chickpea at ICRISAT Patancheru, rabi 2012 (3 reps).
	Nodule number and plant height at 35 days after sowing are in long.
	Coordinates are the center of field BP13B as outlined on the Google map linked in the dataset description.
	MISSING: yield, variety, irrigated, planting_date (year only), harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: glasshouse data.
	NOT PROCESSED: weights, leaf area, root length and root volume per plant, because plant density is not known.
"

	uri <- "doi:10.21421/D2/NRSVYZ"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 2,
		data_organization = "ICRISAT",
		publication = "https://pub.isprd.in/index.php/jfl/article/view/510",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "nodule_plant;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "The role of Amycolatopsis sp. BCA-696 on PGP traits field conditions.xlsx"]
	r <- carobiner::read.excel(f, fix_names = TRUE, na = "NA")
	r <- r[r$Location == "Field", ]
	trt <- trimws(as.character(r$Treatments))
	key <- paste(trt, r$Replication.number, sep = "-")
	u <- r$Days == 35

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT",
		crop = "chickpea",
		treatment = trt[u],
		inoculant = ifelse(trt[u] == "Control", "none", "BCA-696"),
		inoculated = trt[u] != "Control",
		seed_treatment = ifelse(trt[u] == "Control", "none", "BCA-696"),
		rep = as.integer(r$Replication.number[u]),
		yield_part = "seed",
		planting_date = "2012",
		season = "rabi",
		trial_id = "Patancheru_2012",
		plot_id = paste("Field", key[u], sep = "-"),
		on_farm = FALSE,
		is_survey = FALSE,
		longitude = 78.2684,
		latitude = 17.5069,
		geo_uncertainty = 100,
		geo_source = NA,
		geo_from_source = TRUE,
		stringsAsFactors = FALSE
	)

	stopifnot(!anyDuplicated(d$plot_id))
	d$record_id <- seq_len(nrow(d))

	# nodules and height were only measured at 35 DAS
	long <- data.frame(
		record_id = d$record_id,
		DAP = 35L,
		nodule_plant = as.numeric(r$Nod.number[u]),
		plant_height = as.numeric(r$Plant.height[u])
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
