# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# municipality: post-2017 local municipality name (Gurbhakot, Halesi Tuwachung) (checked adm3, adm4, location)
# ward: ward number within municipality (checked adm4, location, site)
# fallow_area: total household fallow land, ha (checked farmland, cropland)
# irrigation_share: share of crop area irrigated, % (checked irrigated, irrigation_amount)
# crop_sold_share: share of crop production sold, % (checked crop_amount_sold, crop_price)

carob_script <- function(path) {

"
BD Nepal Household processed survey 2023 CIMMYT

Dataset processed of a household level survey to describe the main farm characteritics, production and resources allocation in Surkhet (Gurbhakot) and Khotang (Tuwachung) districts, collected between March -June 2023.
"

	issues <- "
	HH_gender has 0/1 values while the codebook states male 1 and female 2; sex omitted rather than guessed.
	Extreme yields (mango up to 629 t/ha, banana up to 283 t/ha, rice up to 79 t/ha) reflect tiny/rounded areas; kept as reported.
	Yield is annual rather than seasonal; seasonal areas (mon_*, sum_*, win_*) were not expanded to avoid double-counting yield.
	OM_used and fertilizer_used are household-level rather than crop-specific; 3 Khotang border points fall in Okhaldhunga in GADM.
	doi:10.25502/xmy5-mx73/d contains the same 413 Surkhet households as this dataset; avoid combining both.
	"

	notes <- "
	820 farm households in Khotang (407) and Surkhet (413), Nepal (Mar-Jun 2023); 390 trailing blank CSV rows omitted.
	Reshaped to household x crop where annual area (su_*, ha) or yield (yield_*, Mg/ha) > 0; yield = Mg/ha * 1000.
	adm1-adm3 follow GADM v4.1 (East/Sagarmatha/Khotang and Mid-Western/Bheri/Surkhet); post-2017 municipality kept separately.
	masayang/masayng mapped to ricebean; ashare rice (rice_as/riceasha) mapped to rice; 14 zero-altitude GPS readings set to NA.
	OM_used and fertilizer_used are household-level indicators (manure_sys, chemfert_inp > 0) repeated per crop row.
	Missing: Planting and harvest dates, season, yield_moisture, variety names, and crop-specific fertilizer nutrient rates are unavailable.
	Not processed: Seasonal area columns (mon_*, sum_*, win_*), su_other (unspecified crop), and area shares (s_*).
	Not processed: Whole-household input totals (chemfert_inp, manure_inp, seed_inp, pest_inp; not crop-specific per-ha rates).
	Not processed: Homestead, fodder, livestock products, mechanization indices, labour/gender, food security, climate perception, and TAPE modules.
	Not processed: data_dictionary.csv: codebook, not an observation table.
	"

	uri <- "doi:10.25502/m8bd-1x28/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIMMYT; IWMI",
		publication = NA,
		project = "Transforming Agrifood Systems in South Asia",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;crop_sold_share",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "bd-nepal-houshold-processed-survey-2023-cimmyt.csv"]

	# Household processed survey table (820 valid households + 390 blank rows)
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
		out[!is.na(x) & abs(x - 0.75) < 1e-6] <- "modern variety; hybrid"
		out[!is.na(x) & abs(x - 0.5) < 1e-6] <- "modern variety"
		out[!is.na(x) & abs(x - 0) < 1e-6] <- "traditional variety"
		other <- !is.na(x) & is.na(out)
		out[other] <- as.character(x[other])
		out
	}

	edu_map <- c(
		"0" = "none",
		"1" = "informal (literate)",
		"2" = "elementary",
		"3" = "secondary",
		"4" = "college"
	)

	stat_map <- c(
		"0" = "unmarried",
		"0.5" = "divorced",
		"1" = "widowed",
		"1.5" = "married"
	)

	# Household-level table (390 trailing rows have blank ID, place, GPS, and crops)
	hh_raw <- trimws(as.character(r1$hh_id2))
	ok_hh <- !is.na(hh_raw) & hh_raw != ""

	dist <- place(r1$district[ok_hh])
	muni <- place(r1$municipality[ok_hh])
	loc <- place(r1$tole_ham[ok_hh])
	loc[is.na(loc)] <- muni[is.na(loc)]
	elev <- as.numeric(r1$altitude[ok_hh])
	# 14 highland GPS readings have corrupt altitude = 0 m
	elev[!is.na(elev) & elev <= 0] <- NA_real_

	d_hh <- data.frame(
		hhid = hh_raw[ok_hh],
		country = "Nepal",
		# GADM v4.1 hierarchy for Nepal: Development Region (adm1), Zone (adm2), District (adm3)
		adm1 = ifelse(dist == "Khotang", "East", ifelse(dist == "Surkhet", "Mid-Western", NA_character_)),
		adm2 = ifelse(dist == "Khotang", "Sagarmatha", ifelse(dist == "Surkhet", "Bheri", NA_character_)),
		adm3 = dist,
		municipality = muni,
		ward = as.integer(r1$ward[ok_hh]),
		location = loc,
		latitude = as.numeric(r1$lat[ok_hh]),
		longitude = as.numeric(r1$long[ok_hh]),
		elevation = elev,
		geo_from_source = TRUE,
		survey_year = 2023L,
		interview_date = "2023",
		age = as.numeric(r1$farm_age[ok_hh]),
		education = unname(edu_map[as.character(r1$farm_edu[ok_hh])]),
		civil_status = unname(stat_map[as.character(r1$HH_stat[ok_hh])]),
		hh_size = as.numeric(r1$HH_hab[ok_hh]),
		market_distance = as.numeric(r1$market_dist[ok_hh]),
		farmland = as.numeric(r1$surface[ok_hh]),
		farmland_rentedin = as.numeric(r1$rentedinland_gen[ok_hh]),
		farmland_rentedout = as.numeric(r1$rentedoutland_gen[ok_hh]),
		fallow_area = as.numeric(r1$fallow_gen[ok_hh]),
		hh_income = as.numeric(r1$income[ok_hh]),
		currency = "NPR",
		TLU = as.numeric(r1$tlu_all[ok_hh]),
		OM_used = ifelse(r1$manure_sys[ok_hh] == 1, TRUE, ifelse(r1$manure_sys[ok_hh] == 0, FALSE, NA)),
		fertilizer_used = ifelse(r1$chemfert_inp[ok_hh] > 0, TRUE, ifelse(r1$chemfert_inp[ok_hh] == 0, FALSE, NA))
	)
	stopifnot(!anyDuplicated(d_hh$hhid))

	# Crop-level reshape from r1
	spec <- data.frame(
		crop = c("banana", "lentil", "maize", "mango", "ricebean", "millet", "potato", "rice", "wheat"),
		area = c("su_banana", "su_lentil", "su_maize", "su_mango", "su_masayang", "su_millet", "su_potato", "su_riceasha", "su_wheat"),
		yield = c("yield_banana", "yield_lentil", "yield_maize", "yield_mango", "yield_masayng", "yield_millet", "yield_potato", "yield_rice_as", "yield_wheat"),
		gen = c("gen_banana", "gen_lentil", "gen_maize", "gen_mango", "gen_masayng", "gen_millet", "gen_potato", "gen_rice_as", "gen_wheat"),
		irri = c("irri_banana", "irri_lentil", "irri_maize", "irri_mango", "irri_masayng", "irri_millet", "irri_potato", "irri_rice_as", "irri_wheat"),
		sell = c("sell_banana", "sell_lentil", "sell_maize", "sell_mango", "sell_masayng", "sell_millet", "sell_potato", "sell_rice_as", "sell_wheat"),
		yield_part = c("fruit", "seed", "grain", "fruit", "seed", "grain", "tubers", "grain", "grain")
	)

	parts <- list()
	for (k in seq_len(nrow(spec))) {
		area <- as.numeric(r1[[spec$area[k]]][ok_hh])
		ymg <- as.numeric(r1[[spec$yield[k]]][ok_hh])
		keep <- (!is.na(area) & area > 0) | (!is.na(ymg) & ymg > 0)
		if (!any(keep)) next
		pct <- as.numeric(r1[[spec$irri[k]]][ok_hh])
		irr <- ifelse(!is.na(pct) & pct > 0, TRUE, ifelse(!is.na(pct) & pct == 0, FALSE, NA))
		parts[[length(parts) + 1L]] <- data.frame(
			hhid = hh_raw[ok_hh][keep],
			crop = spec$crop[k],
			variety_type = vtype(r1[[spec$gen[k]]][ok_hh])[keep],
			field_size = area[keep],
			yield = ymg[keep] * 1000,
			yield_part = spec$yield_part[k],
			irrigated = irr[keep],
			irrigation_share = pct[keep],
			crop_sold_share = as.numeric(r1[[spec$sell[k]]][ok_hh])[keep]
		)
	}

	d1 <- do.call(rbind, parts)
	rownames(d1) <- NULL

	d <- merge(d1, d_hh, by="hhid", all.x=TRUE, sort=FALSE)
	stopifnot(nrow(d) == nrow(d1), !anyNA(d$latitude))
	d$trial_id <- paste(d$hhid, d$crop, sep="_")
	stopifnot(!anyDuplicated(d$trial_id))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
