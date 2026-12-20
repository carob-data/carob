# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop: "gourds" (3 records) is not yet in values_crop.csv (no species specified).

carob_script <- function(path) {

"
Analysis of Household-Level Survey Data: Farm Characteristics and Resource Allocation in Three Regions of Bangladesh (2023)

Dataset processed from a household-level survey to describe the main farm characteristics, production, and resource allocation in two municipalities across three regions of Bangladesh: North (Dinajpur, Nilphamari, Rangpur), West (Nawabganj, Rajshahi), and South (Barguna, Barisal, Patuakhali). Data was collected between December 2022 and June 2023.
"

	issues <- "
	Extreme yields (e.g. potato up to 1,126,400 kg/ha, rice up to 396,000 kg/ha) reflect *_ta rounded to 0.1 ha and raw production outliers; kept as reported.
	Three household head ages below 12 (2, 3, and 5 years) were set to NA as likely entry errors.
	"

	notes <- "
	SI-MFS household survey in North, West, and South Bangladesh (Dec 2022 - Jun 2023); combined workbook used (regional files are exact subsets).
	Seasons aman, boro, and aus mapped to terminag \"aman\", \"boro\", and \"early wet\"; jute yield_part set to \"stems\".
	Crop price derived from crop income (thousands of BDT) divided by kg sold where both are positive; currency is BDT.
	Source *_yield columns are inconsistent with production/area (median 0.2 Mg/ha for rice) and were not used; yields computed as kg/ha.
	Zero production rows with positive area are retained; rows with zero/missing area are omitted.
	Not processed: Regional subset workbooks (BD North/South/West), which duplicate the combined Bangladesh workbook.
	Not processed: incom_gen (mixes BDT and thousands of BDT across sub-components), gender decision-making indices, food security, climate perception, and TAPE scores.
	Not processed: Per-crop labor indices, aggregated all-season crop totals/shares, livestock 0/1 presence flags (TLU retained), orchard/homestead/fodder/aquaculture summaries, and union names.
	"

	uri <- "hdl:11529/10548993"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT; IRRI",
		publication = "hdl:10568/138994",
		project = "SI-MFS",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "BD Bangladesh Houshold processed survey 2023 CIMMYT.xlsx"]

	# Combined Bangladesh household survey database (all 3 regions, 1639 households)
	r <- carobiner::read.excel(f, sheet="DB", na=c("", "NA", "-"))

	adm1_map <- c(
		Barguna="Barisal", Barisal="Barisal", Patuakhali="Barisal",
		Nawabganj="Rajshahi", Rajshahi="Rajshahi",
		Dinajpur="Rangpur", Nilphamari="Rangpur", Rangpur="Rangpur"
	)
	edu_map <- c("1"="informal", "3"="informal literate", "6"="primary", "9"="secondary", "16"="college")

	dh <- data.frame(
		hhid = trimws(as.character(r$ID_typ_orig)),
		country = "Bangladesh",
		adm1 = unname(adm1_map[trimws(as.character(r$distric_cor))]),
		adm2 = trimws(as.character(r$distric_cor)),
		location = carobiner::fix_name(trimws(as.character(r$village)), "title"),
		latitude = as.numeric(r$`_geopoint_latitude`),
		longitude = as.numeric(r$`_geopoint_longitude`),
		geo_from_source = TRUE,
		survey_year = 2023L,
		sex = ifelse(as.numeric(r$hh_h_gender) == 1, "female", "male"),
		age = as.numeric(r$hh_h_age),
		education = unname(edu_map[as.character(as.numeric(r$hh_h_education))]),
		civil_status = ifelse(as.numeric(r$hh_h_marital_st) == 1, "married", "unmarried"),
		hh_size = as.numeric(r$fam_members_c),
		market_distance = as.numeric(r$nearest_market_distance_input_purchase),
		farmland = as.numeric(r$t_land),
		farmland_rentedin = as.numeric(r$leasedin),
		farmland_rentedout = as.numeric(r$leasedgout),
		OM_used = as.numeric(r$sys_manure) == 1,
		TLU = as.numeric(r$tlu),
		currency = "BDT",
		on_farm = TRUE,
		is_survey = TRUE
	)
	# Three household head ages <12 (2, 3, 5) are entry errors
	dh$age[!is.na(dh$age) & dh$age < 12] <- NA_real_

	specs <- data.frame(
		crop = c("rice", "maize", "jute", "wheat", "lentil", "mung bean", "tomato", "potato",
			"onion", "garlic", "turmeric", "ginger", "cabbage", "coriander", "chili pepper",
			"mustard", "groundnut", "sweetpotato", "sunflower", "cumin", "gourds"),
		part = c("grain", "grain", "stems", "grain", "seed", "seed", "fruit", "tubers",
			"bulbs", "bulbs", "rhizome", "rhizome", "leaves", "leaves", "fruit",
			"seed", "seed", "roots", "seed", "seed", "fruit"),
		stub = c("rice", "maize", "jute", "wheat", "lentil", "mungbean", "tomato", "potato",
			"onion", "garlic", "tumeric", "ginger", "cabbage", "coriander", "chili",
			"mustard", "groundnut", "sweetpotato", "sunflower", "cumin", "gourds")
	)
	smap <- c(aman="aman", boro="boro", aus="early wet")
	vt_map <- c("0.1"="local", "0.5"="improved", "1"="hybrid")

	parts <- list()
	for (s in names(smap)) {
		for (i in seq_len(nrow(specs))) {
			st <- specs$stub[i]
			kg_col <- paste0(s, "_", st, "_kg")
			ta_col <- paste0(s, "_", st, "_ta")
			if (st == "lentil") ta_col <- paste0(s, "_lentils_ta")
			if (st == "sunflower" && !ta_col %in% names(r)) ta_col <- paste0(s, "_sunfloer_ta")
			sell_col <- paste0(s, "_", st, "_sell")
			inc_col <- paste0(s, "_", st, "_income")
			if (st == "tomato") inc_col <- paste0(s, "_tomaton_income")
			vt_col <- paste0(s, "_", st, "_variety_type")
			if (st == "lentil") vt_col <- paste0(s, "_lentils_variety_type")
			if (st == "tomato") vt_col <- paste0(s, "_tomate_variety_type")

			kg <- as.numeric(r[[kg_col]])
			ha <- as.numeric(r[[ta_col]])
			ok <- !is.na(kg) & !is.na(ha) & ha > 0
			if (!any(ok)) next

			sell <- as.numeric(r[[sell_col]])[ok]
			inc <- as.numeric(r[[inc_col]])[ok]
			price <- ifelse(!is.na(sell) & sell > 0 & !is.na(inc) & inc > 0, (inc * 1000) / sell, NA_real_)
			vt <- unname(vt_map[as.character(as.numeric(r[[vt_col]])[ok])])

			parts[[length(parts) + 1]] <- data.frame(
				hhid = dh$hhid[ok],
				trial_id = paste(dh$hhid[ok], s, specs$crop[i], sep="_"),
				season = unname(smap[s]),
				crop = specs$crop[i],
				variety_type = vt,
				yield_part = specs$part[i],
				field_size = ha[ok],
				yield = kg[ok] / ha[ok],
				crop_amount_sold = sell,
				crop_price = price
			)
		}
	}
	dc <- do.call(rbind, parts)
	d <- merge(dh, dc, by="hhid")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
