# R script for "carob"
# license: GPL (>=3)

# replaces the 50 yearly IRRI_LTE datasets (now in scripts/_duplicates/IRRI_LTE/)

carob_script <- function(path) {

"
Replication Data: IRRI Long Term Continuous Cropping Experiment

This study contains grain yield data collected from IRRI's long term continuous cropping experiment (LTCCE)
"

notes <- "
	Compiled 55-year LTCCE dataset (1968-2023, 15,296 rows).
	Raw column GYtha is actually grain yield in kg/ha (376-13,121 kg/ha) and is standardized to 14% moisture per IRRI LTCCE protocol (Dobermann et al., 2000).
	Management constants (blanket 26 kg P/ha, 40 kg K/ha, 5 kg Zn/ha, 20x20 cm hills with 3 plants/hill, 14-day transplanting, herbicide use) follow https://lte.irri.org/ltcce.
	In 1992, B_label entries D1N1/D1N2/D2N2 describe spacing and N-split management rather than variety names; they are retained in treatment and set to NA in variety.
	298 rows have missing grain yield (NA) in the source file.
"

	uri <- "doi:10.7910/DVN/HKX9SF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "IRRI LTCCE",
		design = NA,
		data_type = "experiment",
		treatment_vars = "season;variety_code;N_fertilizer",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini",
		carob_date = "2026-12-20",
		carob_completion = 100,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "LTCCE-HP_2068-2023.csv"]
	r <- read.csv(f)

	is_dn <- grepl("^D.N.", r$B_label)
	sub_id <- stats::ave(seq_len(nrow(r)), r$Year, r$Season, r$Afactor, r$Bfactor, r$Rep, FUN=seq_along)
	i <- match(r$Season, c("DS", "EWS", "LWS"))
	pmnt <- c("01", "05", "09")
	hmnt <- c("04", "08", "12")

	# management details from https://lte.irri.org/ltcce (2025-06-13)
	d <- data.frame(
		LTE_name = r$Expt,
		country = "Philippines",
		adm1 = "Laguna",
		location = "Los Baños",
		longitude = 121.2571,
		latitude = 14.1678,
		geo_from_source = FALSE,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		site = r$Site,
		trial_id = paste(r$Year, r$Season, sep="_"),
		planting_date = paste0(r$Year, "-", pmnt[i]),
		harvest_date = paste0(r$Year, "-", hmnt[i]),
		season = c("dry", "early wet", "late wet")[i],
		crop = "rice",
		yield_part = "grain",
		yield_moisture = 14,
		rep = as.integer(r$Rep),
		plot_id = paste(r$Year, r$Season, r$Afactor, r$Bfactor, r$Rep, sub_id, sep="_"),
		treatment = ifelse(is_dn, paste(r$Afactor, trimws(r$B_label), sep="; "), paste(r$Afactor, r$Bfactor, sep="_")),
		yield = as.numeric(r$GYtha), # raw GYtha is in kg/ha
		N_fertilizer = as.numeric(r$A_label),
		P_fertilizer = 26,
		K_fertilizer = 40,
		Zn_fertilizer = 5,
		planting_method = "transplanting",
		transplanting_days = 14,
		row_spacing = ifelse(grepl("^D2", r$B_label), 15, 20),
		plant_spacing = ifelse(grepl("^D2", r$B_label), 15, 20),
		plant_density = ifelse(grepl("^D2", r$B_label), round(3 * 10000 / (0.15 * 0.15)), 750000), # 3 plants/hill
		herbicide_used = TRUE,
		variety_code = paste0(r$Year, "_", r$Bfactor),
		variety = ifelse(is_dn, NA_character_, trimws(r$B_label))
	)

	carobiner::write_files(path, meta, d, notes=notes)
}
