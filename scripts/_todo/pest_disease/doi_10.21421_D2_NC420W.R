# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# harvested_plant_density: harvested plant stand (plants/ha; NPH / 6 m2)
# sound_mature_kernel: sound mature kernel score/count (SMK; docx "Number", values 75-97)

carob_script <- function(path) {

"
Evaluation of elite lines for productivity diseases and drought resistance in the location Buk

Multilocation evaluation of elite breeding lines conducted at three locations viz; BUK, with 20 entries (18 elite lines from ICRISAT and 2 check varieties) was aimed to identify genotypes with high yield potential, dorught resistant and resistant to foliar diseases.        Experimental location on Google Maps
"

	issues <- "
	Plot area (6 m2) not in description; exact from DPWg/DPWkgha and DFWg/DFWkgha on every row.
	DPWkgha80/DFWkgha80 labeled \"at 80 days\" but equal stand-adjusted yields (×64/NPH); excluded.
	Sheet 2 SW_ M_g100sd (46-186 g) differs from Sheet 1 100-seed weight (30-50 g); basis undefined.
	Drought visual score (3-5) scale undefined. CT/SPAD \"150/250days\" exceed a groundnut cycle; stored as timing.
	"

	notes <- "
	Missing: irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Elite groundnut trial at Bayero University Kano (BUK), Nigeria, 2016; 20 entries × 3 reps × 4 blocks.
	Two sheets of the same 60 plots joined by Plot No. DPWkgha = dry pod yield; DFWkgha = dry fodder.
	Foliar diseases (1-9) and repeated CT/SPAD/NDVI stored in long. Coords: gazetteer (not Dataverse bbox).
	Not processed: DPWkgha80, podadjusted, DFWkgha80, fodderadjusted (stand-adjusted; see ISSUES); HPWg, NSP, NMP (undefined).
	Not processed: Sheet 2 SW_ M_g100sd (undefined sample; differs from Sheet 1).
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
		response_vars = "yield;dmy_residue;emergence_days;flowering_days;seed_weight;shelling_percentage;disease_severity;drought_stress;canopy_temperature;SPAD;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Elite groundnut trial in Buk 2016.xlsx"]

	r1 <- carobiner::read.excel(f, sheet = "Groundnut trial-2016", na = "NA")
	r2 <- carobiner::read.excel(f, sheet = "Elite trial in Buk-2016", na = "NA")

	variety <- trimws(r1$Genotype)
	# Plot area = 6 m2 (exact from DPWg / 1000 / DPWkgha * 10000 on all 60 rows)
	plot_area <- 6
	ib <- match(as.character(r1[["Plot No"]]), as.character(r2[["Plot No"]]))

	d <- data.frame(
		variety = variety,
		variety_type = ifelse(variety %in% c("SAMNUT 24", "SAMNUT 25"), "check", "breeding line"),
		treatment = variety,
		rep = as.integer(r1[["Replication number"]]),
		block_id = as.character(r1$Block),
		plot_id = as.character(r1[["Plot No"]]),
		emergence_days = as.numeric(r1$DEM),
		flowering_days = as.numeric(r1$DFF),
		plant_density = as.numeric(r1$NPLE) * 10000 / plot_area,
		harvested_plant_density = as.numeric(r1$NPH) * 10000 / plot_area,
		plot_area = plot_area,
		yield = as.numeric(r1$DPWkgha),
		dmy_residue = as.numeric(r1$DFWkgha),
		seed_weight = as.numeric(r1[["SW_ M_g100sd"]]) * 10,
		shelling_percentage = as.numeric(r1$SH_Calc_pct),
		sound_mature_kernel = as.numeric(r1$SMK),
		drought_stress = as.character(r2$DROUGHT[ib])
	)

	d$crop <- "groundnut"
	d$yield_part <- "pod"
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE
	d$stress <- "disease;drought"
	d$country <- "Nigeria"
	d$adm1 <- "Kano"
	d$location <- "Bayero University Kano"
	d$planting_date <- "2016"
	d$trial_id <- "Buk_2016"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# Gazetteer estimate for BUK campus (Dataverse bbox not used in d)
	d$longitude <- 8.427
	d$latitude <- 11.9703
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$geo_from_source <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))

	n <- nrow(d)
	dis <- data.frame(
		record_id = rep(d$record_id, 3),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r1$ELS_E_1to9, r1$LLS_E_1to9, r2$Rust_E_1to9[ib])),
		severity_scale = "1-9",
		timing = NA_character_,
		canopy_temperature = NA_real_,
		SPAD = NA_real_,
		NDVI = NA_real_
	)
	ph <- data.frame(
		record_id = rep(d$record_id, 4),
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = NA_character_,
		timing = rep(c("150days", "250days", "NDVI1", "NDVI2"), each = n),
		canopy_temperature = c(r2$CT150DAYS[ib], r2$CT250days[ib], rep(NA_real_, n), rep(NA_real_, n)),
		SPAD = c(r2$SPAD150days[ib], r2$SPAD250Days[ib], rep(NA_real_, n), rep(NA_real_, n)),
		NDVI = c(rep(NA_real_, n), rep(NA_real_, n), r2$NDVI1[ib], r2$NDVI2[ib])
	)
	long <- rbind(dis, ph)
	long$order <- as.integer(ave(seq_len(nrow(long)), long$record_id, FUN = seq_along))

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
