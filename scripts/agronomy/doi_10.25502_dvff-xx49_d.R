# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava maize intercropping in Nigeria

ACAI is a 5 year Bill & Melinda Gates Foundation funded project in 5 countries in Africa (Nigeria and Tanzania) providing tailored agronomic advice to small scale cassava growers in the target countries. The project delivers agronomic solutions to imporve cassava root yield and quality and the necessary knowledge base and applications for accessing this knowledge to cassava scaling partners and ultimately farmers in the target countries while instituting the necessary capacity and skills for national system scientists to engage in transformative cassava agronomy.
"

issues <- "
	No location below country level or coordinates exist in the source files.
	Root fresh weights are in kg per plot and plot area is not in the file, so yield and yield_marketable could not be computed.
	land_prep_method (flat_ridge) is only recorded for 78 rows (CIM-1) and NA for all other trials.
"

notes <- "
	Removed 735 exact duplicate rows in cim_ckan.csv (identical across all columns except sequential row ID).
	Dropped measurement-less maize-only rows; maize intercropping is captured via intercrops, intercropped, and intercrop_density on the cassava plot records.
	Mapped flat_ridge Flat -> conventional and Ridged -> ridge tillage; derived fertilizer_type from cim_ckan_treatments.csv.
	Missing: latitude, longitude, planting_date, yield, yield_moisture (not reported or uncomputable without plot area).
	Not processed: per-plot root fresh weights and subsamples (tuberizedRootsFW*, plot area unknown).
"

	uri <- "doi:10.25502/dvff-xx49/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ACAI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;plant_density;N_fertilizer;P_fertilizer;K_fertilizer;land_prep_method",
		response_vars = "root_infection",
		carob_contributor = "Premrose Masunungure",
		carob_date = "2026-07-17",
		carob_completion = 80,
		carob_effort = 8
	)

	f1 <- ff[basename(ff) == "cim_ckan.csv"]
	r <- read.csv(f1)
	# remove exact duplicate export rows (differing only in sequential row ID)
	r <- r[!duplicated(r[, -1]), ]

	# parse ACAI elemental N:P:K rates and fertilizer sources (from cim_ckan_treatments.csv)
	fert_raw <- trimws(r$Fertilizer)
	fert_clean <- sub(" (NPK|MOP)$", "", fert_raw)
	fert_clean[fert_clean == ""] <- "0:0:0"
	npk <- read.table(text = fert_clean, sep = ":", col.names = c("N", "P", "K"))
	ftype <- carobiner::replace_values(fert_raw,
		c("", "90:20:37 NPK", "75:20:90 MOP", "90:20:90 NPK"),
		c("none", "NPK;urea", "NPK;urea;KCl", "urea;TSP;KCl")
	)

	# land preparation (Flat -> conventional, Ridged -> ridge tillage)
	lp <- trimws(r$flat_ridge)
	lp <- carobiner::replace_values(lp, c("", "Flat", "Ridged"), c(NA_character_, "conventional", "ridge tillage"))

	tot_fw <- rowSums(r[, c("tuberizedMarketableRootsFW", "tuberizedDiseasedRootsFW", "tuberizedSmallRootsFW")], na.rm = FALSE)

	d <- data.frame(
		country = r$country,
		trial_id = r$trial_ID,
		plot_id = r$plot_ID,
		treatment = r$trt_code,
		crop = "cassava",
		variety = ifelse(trimws(r$Variety) == "", NA_character_, trimws(r$Variety)),
		plant_density = as.numeric(r$cassava_density),
		intercrops = ifelse(!is.na(r$maize_density) & r$maize_density > 0, "maize", "none"),
		intercropped = !is.na(r$maize_density) & r$maize_density > 0,
		intercrop_density = ifelse(!is.na(r$maize_density) & r$maize_density > 0, as.numeric(r$maize_density), 0),
		harvest_date = as.character(as.Date(r$HarvestDate, format = "%m/%d/%Y")),
		land_prep_method = lp,
		N_fertilizer = as.numeric(npk$N),
		P_fertilizer = as.numeric(npk$P),
		K_fertilizer = as.numeric(npk$K),
		fertilizer_used = npk$N > 0,
		fertilizer_type = ftype,
		root_infection = ifelse(!is.na(tot_fw) & tot_fw > 0, r$tuberizedDiseasedRootsFW / tot_fw, NA_real_),
		on_farm = TRUE,
		is_survey = FALSE,
		irrigated = NA,
		yield_part = "roots",
		yield_isfresh = TRUE
	)

	# remove any residual exact duplicates across retained columns
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
