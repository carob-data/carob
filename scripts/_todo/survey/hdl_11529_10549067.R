# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Gender and Household Seed Security in Nepal

The study of women's involvement and responsibilities within seed systems in Nepal is scarce, despite the widely held belief that women possess extensive knowledge regarding seed selection and preservation, especially concerning maize and wheat, which are vital staple grains in remote mountain communities. Women play various crucial roles in maize and wheat farming, yet major decisions regarding crops management, such as variety selection, are predominantly made by men.
"

	issues <- "
	Source GPS columns are blank; municipality centroids assigned (geo_from_source = FALSE).
	Production in doko/bhari/bora lacks kg equivalents and was omitted from yield.
	Tiny areas push some seed_rate and yield values above typical bounds; kept as reported.
	"

	notes <- "
	Gender and household seed security survey of maize and wheat in Mandan Deupur and Panchpokhari Thangpal (Oct-Nov 2021).
	Area converted from ropani to ha (1 ropani = 508.74 m2). Seed quantities are kg; germination is percent.
	Maize production: muri=63 kg and pathi=3.15 kg; wheat: muri=68 kg and pathi=3.4 kg (Nepal grain volumes).
	Variety, seed_source, and germination taken from the R1/R2 block whose selected crop matches the crop row.
	Livestock herd counts stored in long format. Admin follows GADM 4.1 (adm1=Central, adm2=Bagmati).
	Not processed: Seed-quality/gender perception Likert items, diet recall, agro-biodiversity flags, and free-text comments.
	Not processed: Variety B/C names, agrovet travel time (hours not km), abandoned land area, and questionnaire PDF.
	"

	uri <- "hdl:11529/10549067"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Seed Security Nepal.xlsx"]

	# Household seed security survey main data (250 households)
	r <- carobiner::read.excel(f, sheet="Main Data", col_types="text", na=c("", "NA", "n/a"))

	ropani_ha <- 508.74 / 10000
	marital_map <- c(
		"Unmarried"="unmarried", "Married"="married", "Widow / Widower"="widowed",
		"Seperated"="separated", "Divorce"="divorced"
	)
	owner_map <- c(Men="men", Women="women", Both="both")
	src_code <- c(
		"1"="local market", "2"="farmers group", "3"="cooperative",
		"4"="neighbour exchange", "5"="distant market", "6"="parents home",
		"7"="seed aid", "8"="own saved seed", "9"="informal supplier", "10"="other"
	)

	# Convert production strings that are already in kg, or muri/pathi with stated kg equivalents
	prod_to_kg <- function(x, muri_kg, pathi_kg) {
		z <- tolower(gsub(" ", "", trimws(as.character(x))))
		out <- rep(NA_real_, length(z))
		is_kg <- !is.na(z) & grepl("^[0-9.]+kg$", z)
		is_muri <- !is.na(z) & grepl("^[0-9.]+muri$", z)
		is_pathi <- !is.na(z) & grepl("^[0-9.]+pathi$", z)
		out[is_kg] <- as.numeric(sub("kg$", "", z[is_kg]))
		out[is_muri] <- as.numeric(sub("muri$", "", z[is_muri])) * muri_kg
		out[is_pathi] <- as.numeric(sub("pathi$", "", z[is_pathi])) * pathi_kg
		out
	}
	# Decode Code-3 seed-source strings such as "1 4 7" into lowercase labels
	decode_src <- function(x) {
		parts <- strsplit(gsub(",", " ", trimws(as.character(x))), "\\s+")
		vapply(parts, function(p) {
			p <- p[p %in% names(src_code)]
			if (length(p) == 0) return(NA_character_)
			paste(unname(src_code[p]), collapse="; ")
		}, character(1))
	}
	# Prefer R1 when that respondent selected the crop; otherwise use R2
	pick_by_crop <- function(crop, v1, v2) {
		r1 <- toupper(trimws(r$R1_Crop_Select))
		r2 <- toupper(trimws(r$R2_Crop_Select))
		out <- rep(NA_character_, nrow(r))
		if (is.numeric(v1) || is.numeric(v2)) out <- rep(NA_real_, nrow(r))
		hit1 <- !is.na(r1) & r1 == crop
		out[hit1] <- v1[hit1]
		hit2 <- is.na(out) & !is.na(r2) & r2 == crop
		out[hit2] <- v2[hit2]
		out
	}

	geo <- data.frame(
		location = c("Mandan Deupur", "Panchpokhari Thangpal"),
		adm3 = c("Kavrepalanchok", "Sindhupalchok"),
		longitude = c(85.605, 85.643),
		latitude = c(27.710, 27.968),
		geo_uncertainty = c(12000, 15000),
		geo_source = "municipality centroid verified against GADM 4.1"
	)

	dh <- data.frame(
		hhid = trimws(as.character(r$HH_ID)),
		country = "Nepal",
		adm1 = "Central",
		adm2 = "Bagmati",
		location = carobiner::fix_name(trimws(r$Municipal_Name), "title"),
		survey_year = 2021L,
		is_head = tolower(trimws(r$Resp1_HHH_Yn)) == "yes",
		age = as.numeric(r$Resp1_Age),
		sex = tolower(trimws(r$Resp1_Sex)),
		education_years = as.numeric(r$Resp1_Edcn),
		civil_status = unname(marital_map[trimws(r$Resp1_Marriage)]),
		hh_size = as.numeric(r$Tot_Mem_Num),
		hh_child_5 = as.numeric(r$HHM_Less5),
		hh_elders = as.numeric(r$HHM_More70),
		farmland = as.numeric(r$Tot_AgriLand_Area) * ropani_ha,
		land_ownedby = unname(owner_map[trimws(r$Owner_Land)]),
		electricity = tolower(trimws(r$HH_GridLine_Yn)) == "yes",
		credit_access = tolower(trimws(r$R1_Loan_AbleYn)) == "yes",
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	dh <- merge(dh, geo, by="location", all.x=TRUE)

	ma_ha <- (ifelse(is.na(as.numeric(r$KhetLand_Maize)), 0, as.numeric(r$KhetLand_Maize)) +
		ifelse(is.na(as.numeric(r$BariLand_Maize)), 0, as.numeric(r$BariLand_Maize))) * ropani_ha
	ma_ha[is.na(as.numeric(r$KhetLand_Maize)) & is.na(as.numeric(r$BariLand_Maize))] <- NA_real_
	ma_kg <- prod_to_kg(r$Tot_MaizePrdn, muri_kg=63, pathi_kg=3.15)
	ma_var <- pick_by_crop("MAIZE", trimws(r$R1_VarietyA_Name), trimws(r$R2_VarietyA_Name))
	ma_var[ma_var %in% c("No idea", "no idea", "")] <- NA_character_
	ma_src <- pick_by_crop("MAIZE", decode_src(r$R1_Seed_Source), decode_src(r$R2_Seed_Source))
	ma_germ <- pick_by_crop("MAIZE", as.numeric(r$R1_Germn_Rate), as.numeric(r$R2_Germn_Rate))
	ok_m <- !is.na(ma_ha) & ma_ha > 0 & !is.na(ma_kg)
	d1 <- data.frame(
		hhid = dh$hhid[ok_m],
		trial_id = paste0(dh$hhid[ok_m], "_maize"),
		crop = "maize",
		variety = ma_var[ok_m],
		seed_source = ma_src[ok_m],
		seed_rate = as.numeric(r$Tot_MaizeSeed_Used)[ok_m] / ma_ha[ok_m],
		field_size = ma_ha[ok_m],
		yield_part = "grain",
		yield = ma_kg[ok_m] / ma_ha[ok_m],
		germination_rate = ma_germ[ok_m]
	)

	wh_ha <- (ifelse(is.na(as.numeric(r$KhetLand_Wheat)), 0, as.numeric(r$KhetLand_Wheat)) +
		ifelse(is.na(as.numeric(r$BariLand_Wheat)), 0, as.numeric(r$BariLand_Wheat))) * ropani_ha
	wh_ha[is.na(as.numeric(r$KhetLand_Wheat)) & is.na(as.numeric(r$BariLand_Wheat))] <- NA_real_
	wh_kg <- prod_to_kg(r$Tot_WheatPrdn, muri_kg=68, pathi_kg=3.4)
	wh_var <- pick_by_crop("WHEAT", trimws(r$R1_VarietyA_Name), trimws(r$R2_VarietyA_Name))
	wh_var[wh_var %in% c("No idea", "no idea", "")] <- NA_character_
	wh_src <- pick_by_crop("WHEAT", decode_src(r$R1_Seed_Source), decode_src(r$R2_Seed_Source))
	wh_germ <- pick_by_crop("WHEAT", as.numeric(r$R1_Germn_Rate), as.numeric(r$R2_Germn_Rate))
	ok_w <- !is.na(wh_ha) & wh_ha > 0 & !is.na(wh_kg)
	d2 <- data.frame(
		hhid = dh$hhid[ok_w],
		trial_id = paste0(dh$hhid[ok_w], "_wheat"),
		crop = "wheat",
		variety = wh_var[ok_w],
		seed_source = wh_src[ok_w],
		seed_rate = as.numeric(r$Tot_WheatSeed_Used)[ok_w] / wh_ha[ok_w],
		field_size = wh_ha[ok_w],
		yield_part = "grain",
		yield = wh_kg[ok_w] / wh_ha[ok_w],
		germination_rate = wh_germ[ok_w]
	)

	dc <- carobiner::bindr(d1, d2)
	d <- merge(dh, dc, by="hhid")

	# Livestock herd counts in long format (households present in d only)
	dlong <- rbind(
		data.frame(hhid=dh$hhid, animal="cattle", heads=as.numeric(r$Cow_Num) + as.numeric(r$Ox_Num)),
		data.frame(hhid=dh$hhid, animal="buffalo", heads=as.numeric(r$Buffalo_Num)),
		data.frame(hhid=dh$hhid, animal="goat", heads=as.numeric(r$Goat_Num)),
		data.frame(hhid=dh$hhid, animal="pig", heads=as.numeric(r$Pig_Num)),
		data.frame(hhid=dh$hhid, animal="poultry", heads=as.numeric(r$Poultry_Num)),
		data.frame(hhid=dh$hhid, animal="sheep", heads=as.numeric(r$Sheep_Num)),
		data.frame(hhid=dh$hhid, animal="rabbit", heads=as.numeric(r$Rabbit_Num))
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads > 0 & dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
