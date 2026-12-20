# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_cycle: banana crop cycle number
# total_leaves: total number of functional leaves per plant (TNL)
# leaf_emission_rate: leaf emission rate, leaves/week (LER)
# yls: youngest leaf spotted with stage 6 symptoms, leaf rank (YLS)
# sev_yls: Gauhl severity score (1-6) on youngest leaf spotted (Sev_YLS)
# sex_latent_days: estimated sexual latent period, days (SexLP)
# insl: index of non-spotted leaves without stage 6 symptoms, % (INSL)
# ylst: youngest leaf with visible streaks (stage 2), leaf rank (Ylst)
# sev_ylst: severity score on Ylst (Sev_Ylst)
# incubation_days: estimated incubation period, days (IP)
# instl: index of leaves without visible streaks (stage 2), % (InstL)
# ylmst: youngest leaf with mature streaks (stage 3), leaf rank (Ylmst)
# sev_ylmst: severity score on Ylmst (Sev_YmstL)
# asex_latent_days: estimated asexual latent period, days (AsexLP)
# inmstl: index of leaves without mature streaks (stage 3), % (InstmL)
# fragment_id: leaf fragment identifier (ID_fragment)
# lesion_id: lesion identifier on fragment (ID_lesion)
# lesion_length: lesion length, mm
# lesion_width: lesion width, mm
# lesion_area: lesion area, mm2
# conidiophore_count: counted stomata with mature conidiophores per lesion
# conidiophore_density: mature conidiophore density, stomata/cm2
# necrosis_id: necrosis identifier on fragment (ID_necrosis)
# necrosis_length: necrosis length, mm
# necrosis_width: necrosis width, mm
# necrosis_area: necrosis area, mm2
# perithecia_count: perithecia count per necrosis
# perithecia_density: perithecia density, perithecia/cm2

## NEW VALUES
# growth_stage: p, r, c (undefined phenology codes in source Status)
# pathogen: Pseudocercospora fijiensis (black leaf streak; in disease vocab, not pathogen vocab)

carob_script <- function(path) {

"
Field observations of eleven banana genotypes used to estimate their resistance levels to Pseudocercospora fijiensis in Guadeloupe (2021-2022)

This dataset contains field observations of eleven banana genotypes conducted in 2021 and 2022 at the CIRAD experimental station in Neufchâteau, Guadeloupe (details of the experimental design are provided in the associated publication). These observations were used to estimate different quantitative resistance components of banana to Pseudocercospora fijiensis infectious cycle.
"

	issues <- "
	Title says 11 genotypes in 2021-2022; data have 19 genotypes and dates 2017-2023.
	Global Gaulh mixes 0-1 proportions (mostly 2017-2020) and 0-100 % (mostly 2021-2023); kept as reported.
	Rows 2730-3395 are leaf-fragment lesion/necrosis measurements (Gaulh NA); retained in long.
	Coordinates is plant grid ID (not geography); 1043 rows lack it (unk_* plot_id fallbacks).
	Neufchateau station georeferenced (1 km). Growth-stage codes P/R/C undefined; kept lowercase.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Field BLSD resistance screening at CIRAD Neufchateau, Guadeloupe (Jolivet et al. 2025).
	Plant-level constants in d; repeated disease and lesion measurements in long by date.
	Non-numeric symptom tokens (non, pas de PJFN/L/M, REF) set to NA before coercion.
	Not processed: Observer, add_obs, MLR (used to derive LER), YLS+1 / YLmstL+1 adjacent-leaf ranks.
	Not processed: df_field_dictionary.csv and README.txt (documentation).
	"

	uri <- "doi:10.18167/DVN1/G0ZX4E"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; IT2",
		publication = "doi:10.1111/ppa.70062",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;yls;ylst;ylmst;insl;instl;inmstl",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "df_field.csv"]
	r <- read.csv(f, na.strings = c("NA", ""), check.names = FALSE)
	names(r) <- trimws(names(r))

	clean_chr <- function(x) {
		x <- trimws(gsub("\u00a0", "", as.character(x)))
		x[x == ""] <- NA_character_
		x
	}
	# Known non-numeric tokens from dictionary/symptom notes; then coerce
	num <- function(x) {
		x <- clean_chr(x)
		x[tolower(x) %in% c("non", "pas de pjfn", "pas de pjfl", "pas de pjfm", "ref")] <- NA_character_
		as.numeric(x)
	}

	dt_raw <- clean_chr(r$Date)
	dt <- ifelse(
		grepl("^\\d{2}/\\d{2}/\\d{2}$", dt_raw),
		as.character(as.Date(dt_raw, "%d/%m/%y")),
		as.character(as.Date(dt_raw, "%d/%m/%Y"))
	)

	st_raw <- tolower(clean_chr(r$State))
	stage_map <- c(v = "vegetative", f = "flowering", mort = "dead", p = "p", r = "r", c = "c")
	vtype <- clean_chr(r[["Type Genotype"]])
	plot_id <- clean_chr(r$Coordinates)
	site <- clean_chr(r$Field)
	site[is.na(site)] <- "unknown"
	# 1043 rows lack plant grid Coordinates; give each a unique fallback id
	miss <- which(is.na(plot_id))
	if (length(miss)) plot_id[miss] <- sprintf("unk_%d", miss)
	variety <- clean_chr(r$Genotype)

	# Plant-level table (unique Field x plot_id)
	plant_key <- paste(site, plot_id, sep = "|")
	up <- !duplicated(plant_key)
	d <- data.frame(
		record_id = seq_len(sum(up)),
		trial_id = "Neufchateau",
		site = site[up],
		plot_id = plot_id[up],
		country = "Guadeloupe",
		adm1 = "Basse-Terre",
		adm2 = "Capesterre-Belle-Eau",
		location = "Neufchateau",
		latitude = 16.0808,
		longitude = -61.6029,
		geo_uncertainty = 1000,
		geo_source = "Mapcarta (CIRAD Station de Neufchateau)",
		geo_from_source = FALSE,
		crop = ifelse(!is.na(vtype[up]) & vtype[up] == "Plantain", "plantain", "banana"),
		variety = variety[up],
		variety_type = tolower(vtype[up]),
		treatment = variety[up],
		stress = "disease",
		disease = "black leaf streak",
		pathogen = "Pseudocercospora fijiensis",
		severity_scale = "0-100",
		on_farm = FALSE,
		is_survey = FALSE,
		intercropped = FALSE
	)
	rid <- match(plant_key, plant_key[up])

	long <- data.frame(
		record_id = rid,
		trial_id = "Neufchateau",
		plot_id = plot_id,
		date = dt,
		order = as.integer(num(r$Period_nb)),
		crop_cycle = as.integer(num(r$Cycle)),
		rep = as.integer(num(r$Rep)),
		growth_stage = unname(stage_map[st_raw]),
		disease_severity = clean_chr(r$Gaulh),
		total_leaves = num(r$TNL),
		leaf_emission_rate = num(r$LER),
		yls = num(r$YLS),
		sev_yls = num(r$Sev_YLS),
		sex_latent_days = num(r$SexLP),
		insl = num(r$INSL),
		ylst = num(r$Ylst),
		sev_ylst = num(r$Sev_Ylst),
		incubation_days = num(r$IP),
		instl = num(r$InstL),
		ylmst = num(r$Ylmst),
		sev_ylmst = num(r$Sev_YmstL),
		asex_latent_days = num(r$AsexLP),
		inmstl = num(r$InstmL),
		fragment_id = clean_chr(r$ID_fragment),
		lesion_id = clean_chr(r$ID_lesion),
		lesion_length = num(r$lesion_length),
		lesion_width = num(r$lesion_width),
		lesion_area = num(r$surface_lesion),
		conidiophore_count = num(r$nb_conidio_lesion),
		conidiophore_density = num(r$conidio_lesion),
		necrosis_id = clean_chr(r$ID_necrosis),
		necrosis_length = num(r$necrosis_length),
		necrosis_width = num(r$necrosis_width),
		necrosis_area = num(r$surface_necrosis),
		perithecia_count = num(r$nb_perithecia_necrosis),
		perithecia_density = num(r$perithecia_necrosis)
	)

	# Drop rows with no measured values
	meas <- c(
		"disease_severity", "total_leaves", "leaf_emission_rate", "yls", "sev_yls",
		"sex_latent_days", "insl", "ylst", "sev_ylst", "incubation_days", "instl",
		"ylmst", "sev_ylmst", "asex_latent_days", "inmstl", "lesion_length",
		"lesion_width", "lesion_area", "conidiophore_count", "conidiophore_density",
		"necrosis_length", "necrosis_width", "necrosis_area", "perithecia_count",
		"perithecia_density"
	)
	keep <- rowSums(!is.na(long[meas])) > 0 | !is.na(long$fragment_id) | !is.na(long$lesion_id) | !is.na(long$necrosis_id)
	long <- long[keep, ]
	rownames(long) <- NULL

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
