# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_revenue_: gross crop sales revenue, BDT (checked crop_value, crop_price, crop_amount_sold)
# union_: union administrative unit name below district (checked adm3, adm4, location; upazila is absent)
# gps_from_: place where GPS coordinates were taken (hh, field, other) (checked geo_source)
# fallow_area_: total household fallow land across seasons, ha (checked farmland, cropland)

carob_script <- function(path) {

"
BD North-Bangladesh Household processed survey 2023 CIMMYT

Dataset processed of a household level survey to describe the main farm characteritics, production and resources allocation in North (Dinajpur, Nilphamari, Rangpur), collected on December 2022 -June 2023.
"

	issues <- "
	Extreme calculated yields (e.g. rice > 300 t/ha, potato > 1000 t/ha) reflect 0.1 ha rounding or unit errors; kept as reported.
	Unspecified gourds mapped to bottle gourd; aus season mapped to early wet.
	Source *_yield columns appear scaled by ~1/11000 of production rather than Mg/ha and are not used as yield.
	OM_used is household-level rather than crop-specific; irrigation columns are season averages and not mapped to irrigated.
	"

	notes <- "
	656 farm households in Rangpur division (Dinajpur, Nilphamari, Rangpur), Bangladesh (Dec 2022-Jun 2023); Jahanara et al. (2023), hdl:10568/138991.
	Reshaped to household x season (aman, boro, aus -> early wet) x crop where area (ha) or production (kg) > 0; yield = kg / ha.
	crop_price computed as (crop sales income in thousand BDT * 1000) / crop_amount_sold where sales > 0; currency is BDT.
	variety_type follows the codebook index (1 = hybrid, 0.5 = modern variety, 0.1 = traditional variety); variety names are not reported.
	All 656 GPS points fall inside Rangpur division in GADM v4.1; OM_used is household-level sys_manure repeated per crop row.
	Three impossible household-head ages (2, 3, and 5 years; IDs 502, 509, 548) recoded to NA.
	Missing: Planting and harvest dates, yield_moisture, variety names, and fertilizer nutrient rates are unavailable.
	Not processed: Source *_yield columns (inconsistent with kg/ha) and annual crop totals (*_prod, *_surf, *_yi; seasonal data used instead).
	Not processed: Fodder, orchard, homestead, livestock production/sales, labour, gender control, food security, and climate-perception modules.
	Not processed: Season irrigation shares (*_maincrops_irri) and fertilizer type count (fertilizers_u).
	Not processed: data_dictionary.csv: codebook, not an observation table.
	"

	uri <- "doi:10.25502/0apf-2230/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIMMYT; IRRI",
		publication = "hdl:10568/138991",
		project = "Transforming Agrifood Systems in South Asia",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;crop_price;crop_amount_sold",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "bd-north-bangladesh-houshold-processed-survey-2023-cimmyt.csv"]

	# Household processed survey table (656 households)
	r1 <- utils::read.csv(f1, check.names=FALSE, na.strings=c("", "NA"))

	place <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA")] <- NA_character_
		carobiner::fix_name(x, "title")
	}

	vtype <- function(x) {
		x <- as.numeric(x)
		out <- rep(NA_character_, length(x))
		out[!is.na(x) & abs(x - 1) < 1e-6] <- "hybrid"
		out[!is.na(x) & abs(x - 0.5) < 1e-6] <- "modern variety"
		out[!is.na(x) & abs(x - 0.1) < 1e-6] <- "traditional variety"
		other <- !is.na(x) & is.na(out)
		out[other] <- as.character(x[other])
		out
	}

	edu_map <- c(
		"16" = "college",
		"9" = "secondary",
		"6" = "elementary",
		"3" = "informal (literate)",
		"1" = "informal"
	)

	# Household-level table
	loc <- place(r1$village)
	union_nm <- place(r1$union)
	loc[is.na(loc)] <- union_nm[is.na(loc)]
	hh_age <- as.numeric(r1$hh_h_age)
	# Three household heads have impossible ages (2, 3, 5 years)
	hh_age[!is.na(hh_age) & hh_age < 12] <- NA_real_

	d_hh <- data.frame(
		hhid = as.character(r1$ID),
		country = "Bangladesh",
		# All 3 districts (Dinajpur, Nilphamari, Rangpur) are in Rangpur division (GADM v4.1)
		adm1 = "Rangpur",
		adm2 = place(r1$distric_cor),
		location = loc,
		union_ = union_nm,
		latitude = as.numeric(r1$lat),
		longitude = as.numeric(r1$long),
		geo_from_source = TRUE,
		gps_from_ = trimws(tolower(as.character(r1$geoplace))),
		survey_year = 2023L,
		interview_date = "2023",
		is_head = TRUE,
		sex = ifelse(r1$hh_h_gender == 1, "female", ifelse(r1$hh_h_gender == 0, "male", NA_character_)),
		age = hh_age,
		education = unname(edu_map[as.character(r1$hh_h_education)]),
		civil_status = ifelse(r1$hh_h_marital_st == 1, "married", ifelse(r1$hh_h_marital_st == 0, "unmarried", NA_character_)),
		hh_size = as.numeric(r1$fam_members_c),
		market_distance = as.numeric(r1$nearest_market_distance_input_purchase),
		farmland = as.numeric(r1$t_land),
		farmland_rentedin = as.numeric(r1$leasedin),
		farmland_rentedout = as.numeric(r1$leasedgout),
		fallow_area_ = as.numeric(r1$fallow),
		TLU = as.numeric(r1$tlu),
		OM_used = ifelse(r1$sys_manure == 1, TRUE, ifelse(r1$sys_manure == 0, FALSE, NA))
	)

	# Crop x season reshape from r1
	spec <- data.frame(
		stem = c("rice", "maize", "jute", "wheat", "lentils", "mungbean", "tomato", "potato", "onion", "garlic", "tumeric", "ginger", "cabbage", "coriander", "chili", "mustard", "groundnut", "sweetpotato", "sunflower", "cumin", "gourds"),
		crop = c("rice", "maize", "jute", "wheat", "lentil", "mung bean", "tomato", "potato", "onion", "garlic", "turmeric", "ginger", "cabbage", "coriander", "chili pepper", "mustard", "groundnut", "sweetpotato", "sunflower", "cumin", "bottle gourd"),
		yield_part = c("grain", "grain", "stems", "grain", "seed", "seed", "fruit", "tubers", "bulbs", "bulbs", "rhizome", "rhizome", "leaves", "leaves", "fruit", "seed", "seed", "roots", "seed", "seed", "fruit")
	)

	kg_stem <- function(stem) if (stem == "lentils") "lentil" else stem
	ta_col <- function(s, stem) if (s == "aman" && stem == "sunflower") "aman_sunfloer_ta" else paste0(s, "_", stem, "_ta")
	inc_col <- function(s, stem) if (stem == "tomato") paste0(s, "_tomaton_income") else paste0(s, "_", kg_stem(stem), "_income")
	vt_col <- function(s, stem) if (stem == "tomato") paste0(s, "_tomate_variety_type") else paste0(s, "_", stem, "_variety_type")

	smap <- c(aman="aman", boro="boro", aus="early wet")
	parts <- list()
	for (s in c("aman", "boro", "aus")) {
		for (k in seq_len(nrow(spec))) {
			stem <- spec$stem[k]
			area <- as.numeric(r1[[ta_col(s, stem)]])
			prod <- as.numeric(r1[[paste0(s, "_", kg_stem(stem), "_kg")]])
			keep <- (!is.na(area) & area > 0) | (!is.na(prod) & prod > 0)
			if (!any(keep)) next
			yld <- rep(NA_real_, length(area))
			ok_y <- !is.na(area) & area > 0 & !is.na(prod)
			yld[ok_y] <- prod[ok_y] / area[ok_y]
			sold <- as.numeric(r1[[paste0(s, "_", kg_stem(stem), "_sell")]])
			# Codebook unit for *_income is thousand BDT ("Tk k")
			rev_bdt <- as.numeric(r1[[inc_col(s, stem)]]) * 1000
			price <- rep(NA_real_, length(sold))
			ok_p <- !is.na(sold) & sold > 0 & !is.na(rev_bdt) & rev_bdt > 0
			price[ok_p] <- rev_bdt[ok_p] / sold[ok_p]
			parts[[length(parts) + 1L]] <- data.frame(
				hhid = as.character(r1$ID)[keep],
				crop = spec$crop[k],
				season = unname(smap[s]),
				variety_type = vtype(r1[[vt_col(s, stem)]])[keep],
				field_size = area[keep],
				yield = yld[keep],
				yield_part = spec$yield_part[k],
				crop_amount_sold = sold[keep],
				crop_price = price[keep],
				crop_revenue_ = rev_bdt[keep],
				currency = "BDT"
			)
		}
	}

	d1 <- do.call(rbind, parts)
	rownames(d1) <- NULL

	d <- merge(d1, d_hh, by="hhid", all.x=TRUE, sort=FALSE)
	stopifnot(nrow(d) == nrow(d1), !anyNA(d$latitude))
	d$trial_id <- paste(d$hhid, d$season, d$crop, sep="_")
	stopifnot(!anyDuplicated(d$trial_id))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
