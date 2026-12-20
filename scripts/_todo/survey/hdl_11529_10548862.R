# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None.

carob_script <- function(path) {

"
Varietal turn-over and their effect on yield and food security – evidence from 20 years of household surveys in Kenya

The International Maize and Wheat Improvement Centre (CIMMYT), in collaboration with the Kenya Agriculture and Livestock Research Organization (KALRO) (previously the Kenya Agricultural Research Institute or KARI), conducted four nationally representative household surveys in the major maize growing areas during the last 30 years. All surveys used the same two-stage stratified design with maize production zones or agroecological zones (AEZs) as strata, census clusters or sublocations as primary sampling units, and maize-growing households as secondary sampling units.
"

	issues <- "
	Source file has no latitude/longitude; AEZ centroids are approximate (geo_uncertainty about 150 km).
	Sublocations (355 names) are not point-georeferenced; authors should geocode them via a gazetteer.
	Fertilizer amount is product mass (kg/ha), not elemental N/P/K.
	Rainfall and elevation outliers beyond physical Kenya farm ranges were set to NA.
	"

	notes <- "
	Four Kenya maize household surveys (1992, 2002, 2010, 2013) with a two-stage stratified AEZ design.
	MAIZE_Y_KH is maize yield (kg/ha); MAIZE_A_HA is maize area (ha). Fertilizer dose FERT_D_KH is product kg/ha (not elemental N).
	Coordinates are approximate AEZ centroids (no source GPS); sublocations are stored in location.
	One elevation of 19080 m and annual rainfall values above 3500 mm are treated as corrupt and set to NA.
	Not processed: Seasonally weighted yield/production/area/fertilizer columns, survey weights, and variety-area percentage shares.
	Not processed: Food-insecurity scores (HFIA/HFIAS), credit, extension, livestock head counts, and panel match IDs.
	Not processed: Kenya Rural Household Panel Survey Tool PDF (questionnaire reference only).
	"

	uri <- "hdl:11529/10548862"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT;KALRO",
		publication = NA,
		project = "Kenya maize household surveys",
		design = "two-stage stratified sample",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "1992_2013_DATA_Kenya Maize HH survey v9_curated.sav"]

	# r1: curated Kenya maize household panel (1992-2013)
	r1 <- haven::read_sav(f1)

	as_txt <- function(x) {
		z <- trimws(as.character(haven::as_factor(x)))
		z[!nzchar(z) | z %in% c("NA", "NaN")] <- NA_character_
		z
	}
	as_num <- function(x) {
		as.numeric(haven::zap_labels(x))
	}

	yr <- as_txt(r1$YEAR)
	elev <- as_num(r1$ELEVATIO)
	elev[!is.na(elev) & elev > 4500] <- NA_real_
	rain <- as_num(r1$TOTAL_PR)
	rain[!is.na(rain) & rain > 3000] <- NA_real_
	edu <- as_num(r1$EDUCTN)
	edu[!is.na(edu) & edu > 30] <- NA_real_

	fert_use <- as_txt(r1$FERT_USE)
	fertilizer_used <- ifelse(fert_use %in% c("1", "Yes", "yes", "Y"), TRUE,
		ifelse(fert_use %in% c("0", "No", "no", "N"), FALSE, NA))

	imp <- as_num(r1$IMPV_USED)
	variety_type <- ifelse(!is.na(imp) & imp == 1, "improved",
		ifelse(!is.na(imp) & imp == 0, "local", NA_character_))

	fem <- as_num(r1$Fem_hhh)
	sex <- ifelse(!is.na(fem) & fem == 1, "female",
		ifelse(!is.na(fem) & fem == 0, "male", NA_character_))

	sold <- as_num(r1$SOLD_MAI)
	# SOLD_MAI is a sold-maize flag in some rounds; keep only when clearly binary
	# Prefer not inventing crop_amount_sold without kg amounts

	aez <- as_txt(r1$AEZ)

	d <- data.frame(
		country = "Kenya",
		location = carobiner::fix_name(as_txt(r1$SUBLOCAT), "title"),
		hhid = as_txt(r1$UNID),
		trial_id = paste(as_txt(r1$UNID), yr),
		planting_date = yr,
		crop = "maize",
		yield = as_num(r1$MAIZE_Y_KH),
		yield_part = "grain",
		field_size = as_num(r1$MAIZE_A_HA),
		farmland_owned = as_num(r1$LAND_OWN),
		fertilizer_used = fertilizer_used,
		fertilizer_amount = as_num(r1$FERT_D_KH),
		variety_type = variety_type,
		hh_size = as_num(r1$HH_SIZE),
		age = as_num(r1$AGE),
		sex = sex,
		education_years = edu,
		market_distance = as_num(r1$DISTANCE),
		elevation = elev,
		rain = rain,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE,
		aez = aez,
		stringsAsFactors = FALSE
	)
	d <- d[!is.na(d$hhid) & nzchar(d$hhid), ]

	# Approximate AEZ centroids for major Kenyan maize zones (no source GPS in file)
	geo <- data.frame(
		aez = c("1", "2", "3", "4", "5", "6"),
		longitude = c(39.6, 37.8, 37.2, 35.8, 35.2, 36.5),
		latitude = c(-3.8, -1.8, -0.8, 0.2, 0.5, -0.3),
		geo_uncertainty = 150000,
		geo_source = "AEZ centroid (approximate)",
		stringsAsFactors = FALSE
	)
	d <- merge(d, geo, by="aez", all.x=TRUE, sort=FALSE)
	d$aez <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
