# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# panicles_plant: number of panicles per plant (plot mean, counted for the neck blast assessment)
# panicles_infected_plant: number of neck blast infected panicles per plant (plot mean)
# fingers_panicle: number of fingers per panicle (plot mean, counted for the finger blast assessment)
# fingers_infected_panicle: number of finger blast infected fingers per panicle (plot mean)

carob_script <- function(path) {

"
Replication data for evaluation of blast resistance (FMBN-3) in finger millet conducted at ARS, Vizianagaram during rainy 2020 season

The trial contains information on blast scores (Leaf blast, neck blast and finger blast) carried out on a set of 18 entries at ARS, ANGRAU, Vizianagaram during rainy 2020 season. Blast resistant materials identified from the study could be promoted for release as a variety or as parent in crossing program.
"

issues <- "
	No coordinates in the data file or in the Dataverse metadata, which only give \"Vizianagaram, Andhra Pradesh\".
	ENTRY_TYPE is \"T\" on every row, also for the checks, so the file does not identify them.
	The counts are plot means with one decimal and the number of plants sampled is not stated.
	FBI(%) is not infected fingers / fingers (4.2 of 6.6, but FBI 21.5%); kept as the reported incidence.
"

notes <- "
	MISSING: yield, yield_part, yield_moisture, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer
	Finger millet blast resistance nursery (FMBN-3) with 18 entries x 3 reps at ARS (ANGRAU), Vizianagaram, Andhra Pradesh during rainy (kharif) 2020.
	Sowing date from sheet header is 2020-07-29; Dataverse timePeriodCovered ends 2020-11-06 (not assumed to be harvest_date).
	Leaf blast severity (0-9 scale at 30 DAS and at the soft dough stage) and neck and finger blast incidence (%) are stored in the long table, keyed by record_id.
	NBI(%) agrees with the ratio of infected panicles to panicles, so the panicle counts are per plant; the finger counts are per panicle (6-8 fingers per panicle in finger millet).
	NOT PROCESSED: ENTRY_TYPE (constant), OBS_UNIT_ID (internal id) and Entry No (redundant with DESIGNATION and GID).
"

	uri <- "doi:10.21421/D2/8PJM79"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = "CRP-GLDC",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "FMBN-3 Angrau Viziainagram.xlsx"]
	r <- carobiner::read.excel(f, skip = 6, col_names = FALSE)
	r <- r[!is.na(r[[5]]), ]
	colnames(r) <- c("obs_id", "entry_type", "gid", "designation", "plot_no", "entry_no", "rep_no",
		"lb30", "lb_soft", "neck_panicles", "neck_infected", "neck_pct",
		"finger_n", "finger_infected", "finger_pct")

	d <- data.frame(
		country = "India",
		adm1 = "Andhra Pradesh",
		adm2 = "Vizianagaram",
		location = "ARS Vizianagaram",
		crop = "finger millet",
		variety = trimws(r$designation),
		variety_code = trimws(as.character(r$gid)),
		treatment = trimws(r$designation),
		rep = as.integer(r$rep_no),
		plot_id = as.character(r$plot_no),
		panicles_plant = as.numeric(r$neck_panicles),
		panicles_infected_plant = as.numeric(r$neck_infected),
		fingers_panicle = as.numeric(r$finger_n),
		fingers_infected_panicle = as.numeric(r$finger_infected),
		stress = "disease",
		season = "kharif",
		planting_date = "2020-07-29",
		trial_id = "1",
		record_id = as.integer(seq_len(nrow(r))),
		on_farm = FALSE,
		is_survey = FALSE,
		longitude = 83.3988,
		latitude = 18.1238,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory"
	)
	d$variety_type <- ifelse(d$variety == "Local check", "local check", NA_character_)

	n <- nrow(d)
	long <- rbind(
		data.frame(
			record_id = d$record_id,
			order = rep(1L, n),
			DAP = rep(30L, n),
			growth_stage = rep(NA_character_, n),
			disease = rep("finger millet leaf blast", n),
			disease_severity = as.character(as.numeric(r$lb30)),
			disease_incidence = rep(NA_character_, n),
			severity_scale = rep("0-9", n)
		),
		data.frame(
			record_id = d$record_id,
			order = rep(2L, n),
			DAP = rep(NA_integer_, n),
			growth_stage = rep("soft dough", n),
			disease = rep("finger millet leaf blast", n),
			disease_severity = as.character(as.numeric(r$lb_soft)),
			disease_incidence = rep(NA_character_, n),
			severity_scale = rep("0-9", n)
		),
		data.frame(
			record_id = d$record_id,
			order = rep(3L, n),
			DAP = rep(NA_integer_, n),
			growth_stage = rep(NA_character_, n),
			disease = rep("finger millet neck blast", n),
			disease_severity = rep(NA_character_, n),
			disease_incidence = as.character(as.numeric(r$neck_pct)),
			severity_scale = rep(NA_character_, n)
		),
		data.frame(
			record_id = d$record_id,
			order = rep(4L, n),
			DAP = rep(NA_integer_, n),
			growth_stage = rep(NA_character_, n),
			disease = rep("finger millet finger blast", n),
			disease_severity = rep(NA_character_, n),
			disease_incidence = as.character(as.numeric(r$finger_pct)),
			severity_scale = rep(NA_character_, n)
		)
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
