# R script for "carob"
# license: GPL (>=3)

## REJECTED
# This is a compilation of data that are all in other datasets:
#   crop cuts of 2016: hdl:11529/10548235 has all 1834 records
#   crop cuts of 2015: hdl:11529/10548143 has all 425 records
#   soil samples of 2016: hdl:11529/10548218 (soil_samples) has all 1145 samples with results
#   soil samples of 2015: hdl:11529/2188664 (soil_samples) has 280 of the 281 samples; hdl:11529/10548219 has all 281
#   households (607) and communities (42) of 2016: hdl:11529/10548039 has the complete survey. Here there are only 26 of the
#   1935 variables for the households (identifiers and coordinates), and these data were not used in this script
# The separate datasets are kept because they are more complete, and because the grain yield of 2015 is not adjusted to
# 12.5% moisture here.
# The link between yield and soil is not lost, in both years. The scripts of the crop cuts and of the soil samples now have the
# same hhid: 2016 in 10548235 and 10548218 (445 of the 453 farms with a yield have soil data), and 2015 in 10548143 and
# 2188664 (115 of 137 farms).

carob_script <- function(path) {

"TAMASA Tanzania Agronomy Panel Survey (APS 2016) and Baseline Yield Survey (BYS 2015) crop-cuts and soil samples."

issues <- "
	One BYS 2015 soil sample reports soil_Ca = 29959 mg/kg (exceeding 10000 mg/kg bound); kept as reported.
"

notes <- "
	Combines 2016 APS and 2015 BYS maize crop-cuts with topsoil (0-20 cm) properties in survey, and writes all soil profile depths to soil_samples.
	Soil total N (% by weight in source) is converted to mg/kg (x 10000) in soil_N_total; total C (%) is mapped to soil_C_total; Mehlich-3 P is included; EC.S values (13-321, clearly uS/cm despite 'dS/m' header) are divided by 1000 to mS/cm (dS/m).
	Extraction methods (Mehlich-3 for Al, B, Ca, Fe, K, Mn, Na, P, S, Zn; 1:2 H2O for pH and EC) are documented in var_meta.
"

	uri <- "hdl:11529/10548307"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		project = "TAMASA",
		publication = NA,
		data_organization = "CIMMYT",
		data_type = "crop-cuts",
		response_vars = "none",
		treatment_vars = "none",
		carob_contributor = "Shumirai Manzvera",
		carob_date = "2023-08-25",
		carob_effort = NA,
		carob_modified_by = "Robert Hijmans"
	)

	getdf <- function(r) {
		# Remove summary/missing-value rows (e.g. Country == "Missing values")
		r <- r[!is.na(r$Country) & r$Country == "Tanzania", ]

		d <- data.frame(
			country = as.character(r$Country),
			adm1 = as.character(r$Region),
			adm2 = as.character(r$District),
			adm3 = as.character(r$Ward),
			location = as.character(r$Village),
			elevation = as.numeric(r$Altitude),
			longitude = as.numeric(r$Longitude),
			latitude = as.numeric(r$Latitude),
			geo_from_source = TRUE
		)

		if (!is.null(r$Hamlet)) {
			d$site <- trimws(gsub("\\.", " ", as.character(r$Hamlet)))
			d$site[d$site %in% c("", "n/a", "N/A")] <- NA_character_
		}

		d$adm2 <- gsub("_", " ", d$adm2)
		d$adm3 <- gsub("\\.", " ", d$adm3)
		d$adm3 <- gsub("Kirongosamanga", "Kirongo Samanga", d$adm3)
		for (i in 2:5) {
			d[, i] <- trimws(gsub("n/a", NA, d[, i], ignore.case = TRUE))
			d[, i] <- carobiner::fix_name(d[, i], "title")
		}

		if (!is.null(r$HHID)) {
			d$trial_id <- as.character(r$HHID)
		} else {
			d$trial_id <- as.character(r$Farm)
		}
		d$hhid <- d$trial_id

		if (!is.null(r$`sampling Date`)) d$date <- r$`sampling Date`
		if (!is.null(r$`Grain yield (kg/ha`)) d$yield <- as.numeric(r$`Grain yield (kg/ha`)
		if (!is.null(r$`Plant stands`)) d$plant_density <- 400 * as.numeric(r$`Plant stands`)

		if (!is.null(r$pH)) d$soil_pH <- as.numeric(r$pH)
		if (!is.null(r[["EC.S"]])) d$soil_EC <- as.numeric(r[["EC.S"]]) / 1000
		if (!is.null(r[["C"]])) d$soil_C_total <- as.numeric(r[["C"]])
		if (!is.null(r[["N"]])) d$soil_N_total <- as.numeric(r[["N"]]) * 10000
		if (!is.null(r[["P"]])) d$soil_P <- as.numeric(r[["P"]])
		if (!is.null(r[["Al"]])) d$soil_Al <- as.numeric(r[["Al"]])
		if (!is.null(r[["Na"]])) d$soil_Na <- as.numeric(r[["Na"]])
		if (!is.null(r[["Fe"]])) d$soil_Fe <- as.numeric(r[["Fe"]])
		if (!is.null(r[["K"]])) d$soil_K <- as.numeric(r[["K"]])
		if (!is.null(r[["S"]])) d$soil_S <- as.numeric(r[["S"]])
		if (!is.null(r[["B"]])) d$soil_B <- as.numeric(r[["B"]])
		if (!is.null(r[["Ca"]])) d$soil_Ca <- as.numeric(r[["Ca"]])
		if (!is.null(r[["Mg"]])) d$soil_Mg <- as.numeric(r[["Mg"]])
		if (!is.null(r[["Mn"]])) d$soil_Mn <- as.numeric(r[["Mn"]])
		if (!is.null(r[["Zn"]])) d$soil_Zn <- as.numeric(r[["Zn"]])

		if (!is.null(r$Depth)) {
			p <- strsplit(gsub("–", "-", as.character(r$Depth)), "-")
			p <- do.call(rbind, p)
			d$depth_top <- as.numeric(p[, 1])
			d$depth_bottom <- as.numeric(p[, 2])
		}
		if (!is.null(d$yield)) d <- d[!is.na(d$yield), ]
		d <- d[order(d$trial_id), ]
		d
	}

	soil_cols <- c("trial_id", "soil_pH", "soil_EC", "soil_C_total", "soil_N_total", "soil_P",
		"soil_Al", "soil_Na", "soil_Fe", "soil_K", "soil_S", "soil_B", "soil_Ca", "soil_Mg",
		"soil_Mn", "soil_Zn", "depth_top", "depth_bottom")

	f1 <- ff[basename(ff) == "TAMASA_TZ_APS_CC_2016.xlsx"]
	f2 <- ff[basename(ff) == "TAMASA_TZ_APS_Soil_2016.xlsx"]
	f3 <- ff[basename(ff) == "TZ_TAMASA_BYS_Yield_2015_22June17.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet = "Data")
	r1$HHID <- r1$FarmID
	d1 <- getdf(r1)
	d1 <- d1[!is.na(d1$yield), ]

	r2 <- carobiner::read.excel(f2, sheet = "Data")
	d2 <- getdf(r2)
	d2a <- d2[!is.na(d2$depth_top) & d2$depth_top == 0, soil_cols]
	d2a <- aggregate(d2a[, -1], d2a[, 1, drop = FALSE], function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
	d12 <- merge(d1, d2a, by = "trial_id", all.x = TRUE)
	d12$date <- "2016"

	# Use n_max to avoid reading a summary row that would corrupt dates
	r3 <- carobiner::read.excel(f3, sheet = "Yield Data", n_max = 427)
	d3 <- getdf(r3)
	d3$date <- as.character(as.Date(d3$date))

	r4 <- carobiner::read.excel(f3, sheet = "Soil data")
	d4 <- getdf(r4)
	d4a <- d4[!is.na(d4$depth_top) & d4$depth_top == 0, soil_cols]
	d4a <- aggregate(d4a[, -1], d4a[, 1, drop = FALSE], function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
	d34 <- merge(d3, d4a, by = "trial_id", all.x = TRUE)

	d <- carobiner::bindr(d12, d34)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- "grain"
	d$crop <- "maize"

	var_meta <- data.frame(
		variable = c("soil_pH", "soil_EC", "soil_P", "soil_K", "soil_Ca", "soil_Al", "soil_S", "soil_Mn", "soil_Zn", "soil_Na", "soil_Fe", "soil_B"),
		method = c("1:2 H2O", "1:2 H2O", rep("Mehlich-3", 10))
	)

	carobiner::write_files(path, meta, d, var_meta = var_meta, issues = issues, notes = notes)

	# Write all soil profile samples (all depths and unmatched samples) to soil_samples group
	soil <- carobiner::bindr(d2, d4)
	soil$on_farm <- TRUE
	soil$is_survey <- TRUE
	meta_soil <- meta
	meta_soil$carob_group <- "soil_samples"
	meta_soil$data_type <- "survey"
	carobiner::write_files(path, meta_soil, soil, var_meta = var_meta, issues = issues, notes = notes)
}
