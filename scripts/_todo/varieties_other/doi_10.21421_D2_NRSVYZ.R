# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Data on plant growth-promoting Amycolatopsis sp. in Chickpea and Sorghum for improving growth and yield

This data set contain replicated observations of promising Streptomyces isolates of (BCA-696) was evaluated for their biochemical traits such as production of siderophore, lipase, protease, cellulase, HCN, IAA, and β-1,3-glucanaseas per the protocols. Observations for production of siderophore, lipase, and protease were recorded on a 0–4 rating scale depending on the diameter of the halo zone formed around the culture. Observations of HCN were recorded on a 0–3 rating scale.The selected bacteria were also tested for their physiological traits such as tolerance to salinity, pH, temperature, and fungicides. The field trials were performed in 2012 Rabi (post-rainy) season at ICRISAT. The plot sizes of 4 × 3m ridges in a randomized complete block design (RCBD) were prepared and three replications per treatment were maintained. At 30 DAS, the growth parameters such as nodule number, root weight and shoot weight were recorded and at 60 DAS, plant height, leaf area, leaf weight, pod number, stem weight and root weight were recorded. At final harvest, the growth and yield parameters including the pod weight, seed weight, stover yield, grain yield and total dry matter were recorded. For sorghum, at 60 DAS, growth parameters including the plant height, leaf area, leaf weight, stem weight, root weight and total plant weight were recorded. During the final harvest, the yield parameters including the 1000 seed weight, grain yield, stover yield and total dry matter were recorded.        Experiment location on Google Map
"

issues <- "
	Abstract calls BCA-696 a Streptomyces isolate; the title says Amycolatopsis sp.
	Abstract says field observations at 30 DAS; workbook field rows are 35 and 60 DAS.
	Abstract and paper describe harvest yields, but the workbook has no yield columns.
	Nodule number unit is count, not stated as per plant.
"

notes <- "
	Field rows only: BCA 696 versus control, 3 reps, ICRISAT Patancheru, rabi 2012.
	Plant height at 35 DAS kept on the plot record; 60 DAS height is missing. Variety is not named.
	Coordinates are the center of field BP13B as outlined on the Google map linked in the dataset description (geo_from_source = TRUE).
	MISSING: yield, variety, fertilizer, irrigated, planting and harvest dates.
	NOT PROCESSED: glasshouse rows; sorghum data are absent from the workbook.
	NOT PROCESSED: per-plant weights, leaf area, root length, and root volume without plant density.
	NOT PROCESSED: in vitro biochemical ratings are described in the abstract but not in the workbook.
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
		response_vars = "plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Composer",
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
		inoculant = ifelse(trt[u] == "Control", NA_character_, "BCA-696"),
		seed_treatment = ifelse(trt[u] == "Control", "none", "BCA-696"),
		rep = as.integer(r$Replication.number[u]),
		plant_height = as.numeric(r$Plant.height[u]),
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

	# Plant height is recorded only at 35 DAS; 60 DAS height is missing
	stopifnot(!anyDuplicated(d$plot_id), !anyNA(d$plant_height))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
