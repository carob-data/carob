# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# harvested_plant_density: plants harvested per ha
# sound_mature_kernel: sound mature kernels, %

carob_script <- function(path) {

"
Evaluation of elite lines for productivity diseases and drought resistance in the location Buk

Multilocation evaluation of elite breeding lines conducted at three locations viz; BUK, with 20 entries (18 elite lines from ICRISAT and 2 check varieties) was aimed to identify genotypes with high yield potential, dorught resistant and resistant to foliar diseases.        Experimental location on Google Maps
"

issues <- "
	The scales of the drought score (3-5) and the timing labels of canopy temperature and SPAD are not explained.
	Canopy temperature and SPAD are labelled 150 and 250 days, which is longer than a groundnut season.
	Fertilizer, irrigation and the planting and harvest dates are not reported.
	The 100-seed weight of the second sheet (46-186 g) is not the one of the first sheet (30-50 g); its basis is not stated.
"

notes <- "
	Elite groundnut trial at Bayero University Kano (Nigeria), 2016; 20 entries in 3 replications of 4 blocks.
	The two sheets describe the same 60 plots, in the same order, with the same plot numbers and genotypes.
	The harvested plot area is 6 m2 on every plot (DPWg / DPWkgha and DFWg / DFWkgha).
	DPWkgha (pod) and DFWkgha (fodder) are described as dry weights, but drying was by air; treated as fresh weight.
	Early leaf spot, late leaf spot and rust severity (1-9), canopy temperature, SPAD and NDVI are in the long table.
	NDVI1 and NDVI2 are taken to be the same two moments as canopy temperature and SPAD; that is not stated.
	Coordinates are the center of the Google map linked in the dataset description; other ICRISAT scripts for this station use a point about 4 km to the south.
	MISSING: yield_moisture, planting_date (year only), harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: DPWkgha80, podadjusted, DFWkgha80, fodderadjusted, pod and fodder yields adjusted for the number of plants harvested.
	NOT PROCESSED: DPWg and DFWg (pod and fodder weight per plot; the yields are computed from them).
	NOT PROCESSED: HPWg, NSP and NMP (not defined in the description file; NMP is missing for replication 3).
	NOT PROCESSED: the 100-seed weight of the second sheet, see issues.
"

	uri <- "doi:10.21421/D2/NC420W"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 1,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "3 replications in blocks",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_residue;disease_severity;drought_stress;canopy_temperature;SPAD;NDVI;seed_weight;shelling_percentage;sound_mature_kernel;emergence_days;flowering_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Data file of Elite groundnut trial in Buk 2016.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Groundnut trial-2016", na = "NA")
	r2 <- carobiner::read.excel(f, sheet = "Elite trial in Buk-2016", na = "NA")
	# the sheets have the same plots in the same order
	stopifnot(all(r1[["Plot No"]] == r2[["Plot No"]]), all(trimws(r1$Genotype) == trimws(r2$Genotype)))

	variety <- trimws(r1$Genotype)
	# harvested plot area, exact on every plot
	plot_area <- 6

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kano",
		location = "Bayero University Kano",
		crop = "groundnut",
		variety = variety,
		# the abstract: 18 elite lines and 2 check varieties
		variety_type = ifelse(grepl("^SAMNUT", variety), "released variety", "breeding line"),
		variety_traits = ifelse(grepl("^SAMNUT", variety), "check", NA_character_),
		treatment = variety,
		rep = as.integer(r1[["Replication number"]]),
		block_id = as.character(r1$Block),
		plot_id = as.character(r1[["Plot No"]]),
		plot_area = plot_area,
		emergence_days = as.numeric(r1$DEM),
		flowering_days = as.numeric(r1$DFF),
		plant_density = as.numeric(r1$NPLE) * 10000 / plot_area,
		harvested_plant_density = as.numeric(r1$NPH) * 10000 / plot_area,
		yield = as.numeric(r1$DPWkgha),
		fwy_residue = as.numeric(r1$DFWkgha),
		# 100-seed weight in g
		seed_weight = as.numeric(r1[["SW_ M_g100sd"]]) * 10,
		shelling_percentage = as.numeric(r1$SH_Calc_pct),
		sound_mature_kernel = as.numeric(r1$SMK),
		drought_stress = as.character(r2$DROUGHT),
		yield_part = "pod",
		yield_isfresh = TRUE,
		stress = "disease;drought",
		season = "wet",
		planting_date = "2016",
		trial_id = "Buk_2016",
		record_id = as.integer(seq_len(nrow(r1))),
		on_farm = FALSE,
		is_survey = FALSE,
		# center of the Google map linked in the dataset description
		longitude = 8.4968,
		latitude = 12.0140,
		geo_from_source = TRUE,
		geo_uncertainty = 1000
	)

	n <- nrow(d)
	dis <- data.frame(
		record_id = rep(d$record_id, 3),
		order = rep(1:3, each = n),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r1$ELS_E_1to9, r1$LLS_E_1to9, r2$Rust_E_1to9)),
		severity_scale = "1-9",
		timing = NA_character_,
		canopy_temperature = NA_real_,
		SPAD = NA_real_,
		NDVI = NA_real_
	)
	phys <- data.frame(
		record_id = rep(d$record_id, 2),
		order = rep(4:5, each = n),
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = NA_character_,
		# as labelled in the description file
		timing = rep(c("150 days", "250 days"), each = n),
		canopy_temperature = c(r2$CT150DAYS, r2$CT250days),
		SPAD = c(r2$SPAD150days, r2$SPAD250Days),
		NDVI = c(r2$NDVI1, r2$NDVI2)
	)
	long <- rbind(dis, phys)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
