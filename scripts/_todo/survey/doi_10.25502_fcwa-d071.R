# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"N2Africa impact survey - Malawi, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

	issues <- "
	Coarse 0.1-degree source GPS places 10 border/lakeshore households in Mozambique or Lake Malawi.
	Likely data errors, kept as reported: soybean yield 250 t/ha and groundnut yields up to 90 t/ha on 0.01 ha plots.
	Multi-crop fields without crop-labeled harvests have NA component yields to avoid mixing crop weights.
	No associated publication DOI is given in the deposit.
	"

	notes <- "
	N2Africa 2013 impact survey in four Central Malawi districts (Dedza, Dowa, Ntcheu, Salima).
	Intercropped fields with crop-labeled harvests (\"900 (Maize), 50 (Beans)\") are split into one row per crop.
	Unsigned source gps_latitude (13.2-14.9) are sign-flipped to negative; one missing latitude uses Salima GADM centroid.
	Source GPS has 0.1-degree precision (~11 km); one corrupt altitude (0.09 m in Dedza) is set to NA.
	Household demographics, farmland, and livestock herd counts (in long) are merged on hhid.
	Missing: planting_date, harvest_date, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated
	Not processed: c_land_holding_management_2.csv: min_fert_amount (unit missing from codebook), size_m2 and size_acres (redundant with size_ha).
	Not processed: a_general_1.csv: sector_state (NGO/extension partner organisation, not an administrative unit).
	Not processed: a_general_3.csv, a_general_4.csv: income source shares and household asset values.
	Not processed: b_inputs_1.csv, b_inputs_2.csv: N2Africa inputs received by season; c_land_holding_management.csv: free-text rotations and input sources.
	Not processed: d_crop_production_use.csv: farm-level aggregate production and sales (parallel to plot harvests).
	Not processed: e_changes_*.csv, e_legumes_produced_4_years_ago.csv, f_nutrition_1..4.csv: four-year recall and diet modules.
	"

	uri <- "doi:10.25502/fcwa-d071"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; ICRAF; WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_general_5.csv"]
	f4 <- ff[basename(ff) == "c_land_holding_management.csv"]
	f5 <- ff[basename(ff) == "c_land_holding_management_2.csv"]

	# Household location, GPS, and interview date
	r1 <- read.csv(f1, stringsAsFactors=FALSE)
	# Household demographics and respondent characteristics
	r2 <- read.csv(f2, stringsAsFactors=FALSE)
	# Household livestock herd counts
	r3 <- read.csv(f3, stringsAsFactors=FALSE)
	# Farm-level land size
	r4 <- read.csv(f4, stringsAsFactors=FALSE)
	# Field-level crop production, inputs, and harvests
	r5 <- read.csv(f5, stringsAsFactors=FALSE)

	# --- d1: Location and interview date ---
	# gps_dec_* are empty; gps_latitude is unsigned southern latitude (13.2-14.9)
	lat <- -abs(as.numeric(r1$gps_latitude))
	lon <- as.numeric(r1$gps_longitude)
	elev <- as.numeric(r1$gps_altitude)
	# One Dedza record has corrupt GPS elevation 0.09 m
	elev[!is.na(elev) & (elev < 100 | elev > 3000)] <- NA_real_

	yy <- as.integer(r1$date_interview_yyyy)
	mm <- as.integer(r1$date_interview_mm)
	dd <- as.integer(r1$date_interview_dd)
	okd <- !is.na(yy) & yy >= 2000 & !is.na(mm) & mm >= 1 & mm <= 12 & !is.na(dd) & dd >= 1 & dd <= 31
	idate <- rep(NA_character_, nrow(r1))
	idate[okd] <- sprintf("%04d-%02d-%02d", yy[okd], mm[okd], dd[okd])

	# Malawi GADM 4.1 adm1 = District (Dedza, Dowa, Ntcheu, Salima)
	d1 <- data.frame(
		hhid = trimws(as.character(r1$farm_id)),
		country = "Malawi",
		adm1 = carobiner::fix_name(trimws(r1$action_site), "title"),
		location = carobiner::fix_name(trimws(r1$village), "title"),
		longitude = lon,
		latitude = lat,
		elevation = elev,
		interview_date = idate
	)
	d1$location[d1$location == ""] <- NA_character_
	d1$geo_from_source <- !is.na(d1$longitude) & !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 11000, 25000)
	d1$geo_source <- ifelse(d1$geo_from_source, "source GPS (0.1 deg)", "GADM 4.1 adm1 centroid")
	# One Salima household (IS_MAL167) lacks latitude; use Salima GADM adm1 centroid
	miss_xy <- !d1$geo_from_source
	d1$latitude[miss_xy] <- -13.780
	d1$longitude[miss_xy] <- 34.459
	d1 <- d1[!duplicated(d1$hhid), ]

	# --- d2: Household demographics ---
	sex <- tolower(trimws(r2$sex_farmer))
	sex[sex == "f"] <- "female"
	sex[sex == "m"] <- "male"
	sex[!sex %in% c("female", "male")] <- NA_character_

	head_raw <- tolower(trimws(r2$farmer_head_hh))
	is_head <- ifelse(head_raw == "y", TRUE, ifelse(head_raw == "n", FALSE, NA))

	age <- as.numeric(r2$age_farmer)
	age[age <= 0] <- NA_real_

	edu <- tolower(trimws(r2$highest_education_hh))
	edu[edu == "no formal education"] <- "none"
	edu[edu %in% c("secodanry", "seconday")] <- "secondary"
	edu[edu == "tertially"] <- "tertiary"
	edu[edu == ""] <- NA_character_

	d2 <- data.frame(
		hhid = trimws(as.character(r2$farm_id)),
		sex = sex,
		age = age,
		is_head = is_head,
		hh_size = as.numeric(r2$total_number_hh),
		# Survey age brackets are 0-16, 17-35, 36-60, >60
		hh_child_18 = as.numeric(r2$children_0_16),
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_60),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_60),
		hh_elder_women = as.numeric(r2$females_over_60),
		hh_elder_men = as.numeric(r2$males_over_60),
		hh_elders = as.numeric(r2$females_over_60) + as.numeric(r2$males_over_60),
		education = edu
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# --- d3: Farm-level land size ---
	farmland <- as.numeric(r4$farm_size_ha)
	farmland[farmland <= 0] <- NA_real_
	d3 <- data.frame(
		hhid = trimws(as.character(r4$farm_id)),
		farmland = farmland
	)
	d3 <- d3[!duplicated(d3$hhid), ]

	# --- d4: Field-level crop production (splitting intercrops per component) ---
	map_crop_token <- function(z) {
		z <- tolower(gsub("\\s+", " ", trimws(z)))
		z <- gsub("\\([^)]*\\)", " ", z)
		z <- gsub("[0-9]+([.,][0-9]+)?\\s*%", " ", z)
		z <- trimws(z)
		if (!nzchar(z)) return(NA_character_)
		if (grepl("sweet ?potato", z)) return("sweetpotato")
		if (grepl("irish potato|^potato", z)) return("potato")
		if (grepl("ground ?bean|groundbeansa|bambara", z)) return("bambara groundnut")
		if (grepl("soy groundnut", z)) return("groundnut")
		if (grepl("soy|soya", z)) return("soybean")
		if (grepl("ground ?nut|grounsnut", z)) return("groundnut")
		if (grepl("cow ?pea|copwea", z)) return("cowpea")
		if (grepl("pigeon ?pea|pegion", z)) return("pigeon pea")
		if (grepl("^beans?$", z)) return("common bean")
		if (grepl("maize|miaze", z)) return("maize")
		if (grepl("millet", z)) return("pearl millet")
		if (grepl("sun ?flower", z)) return("sunflower")
		if (z %in% c("cabbage", "cassava", "cotton", "rice", "sorghum", "tobacco", "tomato")) return(z)
		z
	}

	clean_fert <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		used <- rep(NA, length(x))
		for (i in seq_along(x)) {
			s <- tolower(x[i])
			if (is.na(s) || !nzchar(s) || s == "n/a") next
			if (s %in% c("none", "n")) {
				out[i] <- "none"
				used[i] <- FALSE
				next
			}
			labs <- character()
			if (grepl("23[:.;]21|11[:.;]21|chitowe", s)) labs <- c(labs, "NPS")
			if (grepl("\\bnpk\\b", s) && !grepl("23[:.;]21", s)) labs <- c(labs, "NPK")
			if (grepl("urea|\\bure\\b", s)) labs <- c(labs, "urea")
			if (grepl("\\bcan\\b", s)) labs <- c(labs, "CAN")
			if (grepl("d[- .]*comp|super[- ]?d|super compound", s)) labs <- c(labs, "D-compound")
			if (grepl("sympa", s)) labs <- c(labs, "sympal")
			if (grepl("\\btsp\\b|\\bstp\\b", s)) labs <- c(labs, "TSP")
			if (grepl("supetriphosphate", s)) labs <- c(labs, "SSP")
			if (grepl("cotton fert", s)) labs <- c(labs, "unknown")
			if (length(labs)) {
				out[i] <- paste(unique(labs), collapse=";")
				used[i] <- TRUE
			}
		}
		list(type = out, used = used)
	}

	yield_part_map <- c(
		maize = "grain", "pearl millet" = "grain", rice = "grain", sorghum = "grain",
		soybean = "seed", "common bean" = "seed", cowpea = "seed", groundnut = "seed",
		"pigeon pea" = "seed", "bambara groundnut" = "seed", sunflower = "seed",
		cassava = "roots", sweetpotato = "roots", potato = "tubers",
		tobacco = "leaves", cabbage = "leaves", tomato = "fruit", cotton = "lint"
	)

	fert_res <- clean_fert(r5$min_fert_type)
	om_raw <- toupper(trimws(r5$organic_input_applied))
	om_used <- ifelse(om_raw == "Y", TRUE, ifelse(om_raw == "N", FALSE, NA))
	ino_raw <- toupper(trimws(r5$inoculant_applied))
	inoculated <- ifelse(ino_raw == "Y", TRUE, ifelse(ino_raw == "N", FALSE, NA))
	var_raw <- trimws(as.character(r5$varieties))
	var_raw[var_raw %in% c("", "NA", "N/A", "-88")] <- NA_character_
	size_ha <- as.numeric(r5$size_ha)
	size_ha[size_ha <= 0] <- NA_real_
	unit_kg <- tolower(trimws(r5$weight_unit)) %in% c("kg", "kgs")

	# Disambiguate fields coded as 0 within the same household
	fid_raw <- as.character(r5$field)
	fid_seq <- stats::ave(seq_len(nrow(r5)), r5$farm_id, FUN=seq_along)
	field_id_vec <- ifelse(fid_raw == "0" | is.na(fid_raw) | fid_raw == "", paste0("f", fid_seq), fid_raw)

	rows <- vector("list", nrow(r5))
	for (i in seq_len(nrow(r5))) {
		cg <- trimws(as.character(r5$crops_grown[i]))
		if (is.na(cg) || !nzchar(cg)) next
		raw_parts <- trimws(unlist(strsplit(cg, ",|;|/|\\+| and ", perl=TRUE)))
		raw_parts <- raw_parts[nzchar(raw_parts)]
		crops <- vapply(raw_parts, map_crop_token, character(1), USE.NAMES=FALSE)

		pcts <- vapply(raw_parts, function(p) {
			m <- regexpr("[0-9]+([.,][0-9]+)?\\s*%", p)
			if (m[1] == -1) return(NA_real_)
			val <- regmatches(p, m)
			as.numeric(sub(",", ".", sub("\\s*%$", "", val))) / 100
		}, numeric(1), USE.NAMES=FALSE)

		keep_k <- !is.na(crops)
		if (!any(keep_k)) next
		crops_k <- crops[keep_k]
		pcts_k <- pcts[keep_k]
		uc <- unique(crops_k)
		n_c <- length(uc)
		comp_pct <- vapply(uc, function(cn) {
			v <- pcts_k[crops_k == cn]
			if (all(is.na(v))) NA_real_ else sum(v, na.rm=TRUE)
		}, numeric(1), USE.NAMES=FALSE)

		# Parse harvest amount (kg): plain numbers for single-crop, "QTY (CROP)" pairs for intercrops
		ha_str <- trimws(as.character(r5$harvest_amount[i]))
		comp_harv <- rep(NA_real_, n_c)
		if (unit_kg[i] && !is.na(ha_str) && nzchar(ha_str) && !ha_str %in% c("-88", "-99")) {
			if (n_c == 1 && grepl("^[0-9]+(\\.[0-9]+)?$", ha_str)) {
				comp_harv[1] <- as.numeric(ha_str)
			} else if (n_c == 1 && grepl("^286 - \\(Nsinjiro", ha_str)) {
				# Two groundnut varieties (110 + 176 = 286 kg) on one sole groundnut field
				comp_harv[1] <- 286
			} else if (grepl("\\(", ha_str)) {
				# Handle minor missing-paren typo "16 Cow Peas)" before matching QTY (CROP) pairs
				ha_clean <- sub("16 Cow Peas\\)", "16 (Cow Peas)", ha_str)
				m <- gregexpr("[0-9]+(\\.[0-9]+)?\\s*(?:kg)?\\s*\\([^)]+\\)", ha_clean, ignore.case=TRUE, perl=TRUE)
				hits <- regmatches(ha_clean, m)[[1]]
				for (h in hits) {
					q_val <- as.numeric(sub("^([0-9]+(?:\\.[0-9]+)?).*", "\\1", h, perl=TRUE))
					lbl <- sub("^[^(]*\\(([^)]+)\\).*", "\\1", h, perl=TRUE)
					cname <- map_crop_token(lbl)
					idx <- match(cname, uc)
					if (!is.na(idx)) {
						comp_harv[idx] <- if (is.na(comp_harv[idx])) q_val else comp_harv[idx] + q_val
					}
				}
			}
		}

		inter_vec <- if (n_c > 1) {
			vapply(seq_len(n_c), function(k) paste(uc[-k], collapse=";"), character(1))
		} else {
			NA_character_
		}

		rows[[i]] <- data.frame(
			hhid = trimws(as.character(r5$farm_id[i])),
			field_id = field_id_vec[i],
			plot_id = field_id_vec[i],
			crop = uc,
			intercropped = n_c > 1,
			intercrops = inter_vec,
			intercrop_fraction = if (n_c > 1) comp_pct else NA_real_,
			variety = if (n_c == 1) var_raw[i] else NA_character_,
			field_size = size_ha[i],
			yield = ifelse(!is.na(size_ha[i]) & size_ha[i] > 0, comp_harv / size_ha[i], NA_real_),
			yield_part = unname(yield_part_map[uc]),
			yield_isfresh = NA,
			fertilizer_type = fert_res$type[i],
			fertilizer_used = fert_res$used[i],
			OM_used = om_used[i],
			inoculated = inoculated[i]
		)
	}
	d4 <- do.call(rbind, rows)
	d4$intercrop_fraction[!is.na(d4$intercrop_fraction) & d4$intercrop_fraction > 1] <- NA_real_

	# --- dlong: Household livestock herd counts ---
	anim_raw <- tolower(trimws(r3$livestock_type))
	anim <- rep(NA_character_, length(anim_raw))
	anim[grepl("^cattle", anim_raw)] <- "cattle"
	anim[anim_raw == "chicken"] <- "chicken"
	anim[anim_raw == "ducks"] <- "duck"
	anim[anim_raw == "goats"] <- "goat"
	anim[grepl("guinea fowl", anim_raw)] <- "guinea fowl"
	anim[anim_raw %in% c("pigeon", "pigeons", "pegions", "doves")] <- "pigeon"
	anim[anim_raw == "pigs"] <- "pig"
	anim[anim_raw %in% c("rabbits", "rabits", "hare", "hares")] <- "rabbit"
	anim[anim_raw == "sheep"] <- "sheep"

	dlong_raw <- data.frame(
		hhid = trimws(as.character(r3$farm_id)),
		animal = anim,
		heads = as.numeric(r3$livestock_number)
	)
	dlong_raw <- dlong_raw[!is.na(dlong_raw$animal) & !is.na(dlong_raw$heads) & dlong_raw$heads > 0, ]
	dlong <- stats::aggregate(heads ~ hhid + animal, data=dlong_raw, FUN=sum)

	# --- Assemble final d ---
	d <- merge(d4, d1, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, d2, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, d3, by="hhid", all.x=TRUE, sort=FALSE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste0(d$hhid, "_", d$field_id)

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
