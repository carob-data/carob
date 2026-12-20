# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# harvested_plant_density: harvested plant stand (plants/ha; NPH / 6 m2)
# sound_mature_kernel: sound mature kernels (SMK; unit unstated, values typically %)

carob_script <- function(path) {

"
Evaluation of elite lines for productivity diseases and drought resistance in the location Minjibir

Multilocation evaluation of elite breeding lines conducted at three locations viz; BUK, with 20 entries (18 elite lines from ICRISAT and 2 check varieties) was aimed to identify genotypes with high yield potential, dorught resistant and resistant to foliar diseases.        Experimental location on Google Maps
"

	issues <- "
	Fertilizer, irrigation, and exact planting/harvest dates unreported.
	SPAD/CT \"150/250days\" labels exceed a groundnut season; stored as timing, not DAP.
	Drought score (1-3) scale undefined in the description.
	Description says 100-seed weight in cm; values (27-48) are grams (×10 for seed_weight).
	"

	notes <- "
	Missing: irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Elite groundnut trial at Minjibir (Kano, Nigeria), 2016: 18 ICRISAT lines + SAMNUT 24/25, 3 reps × 4 blocks.
	Sheets matched by Plot No. Harvested plot area exactly 6 m2 from DPWg/DPWkgha and DFWkg/DFWkgha.
	ELS/LLS/Rust (1-9), SPAD, canopy_temperature, NDVI in long. Coords: gazetteer (not Dataverse bbox).
	Not processed: DPWkgha80, Pod adjusted, DFWkgha80, Fodder adjusted (stand-adjusted = DPWkgha×64/NPH).
	Not processed: HPWg (undefined); NMP, NSP (undefined; NMP missing for rep 3).
	Not processed: Sheet 2 SW (shelled seed g from 200 g pods; redundant with SH_Calc_pct).
	"

	uri <- "doi:10.21421/D2/TEFCSJ"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;dmy_residue;disease_severity;drought_stress;emergence_days;flowering_days;seed_weight;shelling_percentage;SPAD;NDVI;canopy_temperature",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Elite groundnut trial in Minjibir 2016.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Elite groundnut trial-2016", na = "NA")
	r2 <- carobiner::read.excel(f, sheet = "Groundnut trial-2016", na = "NA")

	plot_id <- as.character(r1[["Plot No"]])
	ib <- match(plot_id, as.character(r2[["Plot No"]]))
	variety <- trimws(r1$Genotypes)
	# Harvested plot area is 6 m2 (10 * DPWg / DPWkgha == 6 and 10000 * DFWkg / DFWkgha == 6)
	plot_area <- 6

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kano",
		adm2 = "Minjibir",
		location = "Minjibir",
		crop = "groundnut",
		variety = variety,
		variety_type = ifelse(grepl("^SAMNUT", variety), "check", NA_character_),
		treatment = variety,
		rep = as.integer(r1[["Replication number"]]),
		block_id = as.character(r1$Block),
		plot_id = plot_id,
		plot_area = plot_area,
		emergence_days = as.numeric(r1$DEM),
		flowering_days = as.numeric(r1$DF50),
		plant_density = as.numeric(r1$NPLE) * 10000 / plot_area,
		harvested_plant_density = as.numeric(r1$NPH) * 10000 / plot_area,
		yield = as.numeric(r1$DPWkgha),
		dmy_residue = as.numeric(r1$DFWkgha),
		# 100-seed weight in g (description mistakenly says cm), converted to 1000-seed weight
		seed_weight = as.numeric(r1[["SW_ M_g100sd"]]) * 10,
		shelling_percentage = as.numeric(r1$SH_Calc_pct),
		sound_mature_kernel = as.numeric(r1$SMK),
		drought_stress = as.character(r2$DROUGHT[ib])
	)

	d$yield_part <- "pod"
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE
	d$stress <- "disease;drought"
	d$planting_date <- "2016"
	d$trial_id <- "Minjibir_2016"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# Gazetteer / companion ICRISAT Minjibir point (Dataverse bbox not used in d)
	d$longitude <- 8.6142
	d$latitude <- 12.1936
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$geo_from_source <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))

	n <- nrow(d)
	dis <- data.frame(
		record_id = rep(d$record_id, 3),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r2$ELS[ib], r2$LLS[ib], r2$Rust[ib])),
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
		canopy_temperature = as.numeric(c(r2$CT150DAY[ib], r2$CT250days[ib], rep(NA_real_, n), rep(NA_real_, n))),
		SPAD = as.numeric(c(r2$SPAD150Days[ib], r2$SPAD250days[ib], rep(NA_real_, n), rep(NA_real_, n))),
		NDVI = as.numeric(c(rep(NA_real_, n), rep(NA_real_, n), r1$NDVI1, r1$NDVI2))
	)
	long <- rbind(dis, ph)
	long$order <- as.integer(ave(seq_len(nrow(long)), long$record_id, FUN = seq_along))

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
