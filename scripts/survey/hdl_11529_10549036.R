# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Landscape diagnostic survey data of wheat production practices and yield of 2018, 2019, 2020, 2021 from Nepal's Terai

The objective of the Landscape Diagnostic Survey (LDS) for wheat is to bridge the existing data-gap around current production practices of wheat, and also to help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within the Feed the Future (FtF) districs. The data has been collected from farmers largest wheat plot for 2018, 2019, 2020 and 2021. The surveys for the  year 2020, and 2021 were done via phone surveys due to COVID and can be used as panel data with the hhid. Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet. The sample size for this survey in 2018 is 1577 households, in 2019 is 1207 households, in 2020 is 1028 households, and 953 households for 2021. The inputs use were asked for largest rice grown plots as farms may have multiple plots and inputs use might be different in different plots.
"

issues <- "
	NPK fertilizer grade is not stated; elemental N/P/K rates are left NA for plots applying unspecified NPK.
	A small number of records report local_to_ha = 0.6 for Bigha (ha/Bigha instead of Bigha/ha); normalized using standard 1.477 Bigha/ha.
	Formulated pesticide doses (herbicide_amount, insecticide_amount, fungicide_amount in mixed mL/mg per plot without a.i. %) cannot be standardized to kg a.i./ha and are omitted.
"

notes <- "
	All land areas in local land units (Kattha, Bigha, Acre, Guntha) are converted to hectares via area / local_to_ha; largest-plot inputs (seed, OM, total basal+topdress fertilizers) are divided by surveyed_plot_ha and yield by total_crop_cult_area_ha.
	Erroneous GPS coordinates in 43 Terai municipalities are replaced with municipality centroids (geo_from_source = FALSE).
	harvest_date == '2032-03-27' corrected to '2021-03-27'; impossible durations (<=10 days or >=366 days) set to NA.
	NOT PROCESSED: herbicide_amount, insecticide_amount, fungicide_amount (formulated mL/mg per plot without a.i. concentration); cropcut quadrant sub-samples (present for 627 rows).
"

	uri <- "hdl:11529/10549036"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; IRRI",
		publication = NA,
		project = NA,
		carob_date = "2026-06-01",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 90
	)

	f2 <- ff[basename(ff) == "Nepal_wheat_LDS_datasets_2018_2019_2020_2021_anonymized.csv"]
	r2 <- read.csv(f2, na = "")

	# Fix Bigha rows where local_to_ha was entered as ha/Bigha (~0.6) instead of Bigha/ha (~1.477)
	l2ha <- as.numeric(r2$local_to_ha)
	l2ha[r2$llu == "Bigha" & !is.na(l2ha) & l2ha < 1] <- 1.477
	cult_ha <- r2$total_crop_cult_area / l2ha
	cult_ha[!is.na(cult_ha) & cult_ha <= 0] <- NA
	plot_ha <- r2$surveyed_plot / l2ha
	plot_ha[!is.na(plot_ha) & plot_ha <= 0] <- NA

	# Total (basal + topdress) fertilizer quantities on the largest plot (kg)
	nz <- function(x) ifelse(is.na(x), 0, as.numeric(x))
	urea_kg <- nz(r2$total_urea_applied)
	dap_kg <- nz(r2$total_dap_applied)
	mop_kg <- nz(r2$total_mop_applied)
	ssp_kg <- nz(r2$total_ssp_applied)
	tsp_kg <- nz(r2$total_tsp_applied)
	npk_kg <- nz(r2$total_npk_appled)
	npks_kg <- nz(r2$total_npks_applied)
	znso4_kg <- nz(r2$total_znso4_applied)
	boron_kg <- nz(r2$total_boron_applied)
	gyp_kg <- nz(r2$total_gypsum_applied)

	fert_tot_kg <- urea_kg + dap_kg + mop_kg + ssp_kg + tsp_kg + npk_kg + npks_kg + znso4_kg + boron_kg + gyp_kg
	has_npk_unk <- npk_kg > 0
	N_kg <- ifelse(has_npk_unk, NA_real_, urea_kg * 0.46 + dap_kg * 0.18 + npks_kg * 0.08)
	P_kg <- ifelse(has_npk_unk, NA_real_, dap_kg * 0.201 + ssp_kg * 0.0874 + tsp_kg * 0.201 + npks_kg * 0.21)
	K_kg <- ifelse(has_npk_unk, NA_real_, mop_kg * 0.498 + npks_kg * 0.07)
	S_kg <- ifelse(has_npk_unk, NA_real_, ssp_kg * 0.12 + npks_kg * 0.04)

	om_cols <- c("fym_applied_qty", "qty_compost", "qty_cowdung", "green_manure_amount")
	om_kg <- ifelse(rowSums(!is.na(r2[, om_cols])) == 0, NA_real_, rowSums(r2[, om_cols], na.rm = TRUE))

	irr_raw <- ifelse(grepl("Other", r2$source_of_irrigation), r2$source_irrigation_others, r2$source_of_irrigation)
	irr_src <- tolower(trimws(as.character(irr_raw)))
	irr_src[grepl("bore|boring|pump|tubewell|tube well|ground|well", irr_src)] <- "groundwater"
	irr_src[grepl("canal|project", irr_src)] <- "canal"
	irr_src[grepl("river|stream", irr_src)] <- "river"
	irr_src[grepl("pond|stagnant|tank", irr_src)] <- "pond"
	irr_src[grepl("^lift$", irr_src)] <- "surface water"
	irr_src[grepl("tap", irr_src)] <- "piped supply"
	irr_src[grepl("rain", irr_src)] <- "harvested rainwater"
	irr_src[grepl("no irrigation|none", irr_src)] <- "none"
	irr_src[irr_src == ""] <- NA

	d <- data.frame(
		hhid = ifelse(!is.na(r2$UID), as.character(r2$UID), as.character(r2$name)),
		country = r2$country,
		adm1 = carobiner::fix_name(r2$adm_1, "title"),
		adm2 = carobiner::fix_name(r2$adm_2, "title"),
		adm3 = carobiner::fix_name(r2$adm_3, "title"),
		farmer_gender = tolower(trimws(r2$sex)),
		age = as.numeric(r2$age),
		education = trimws(r2$edu),
		crop = "wheat",
		crop_cut = grepl("yes", tolower(r2$cropcut_done)),
		cropland = r2$total_cultivated_land / l2ha,
		field_size = plot_ha,
		soil_texture = trimws(r2$soil_texture),
		previous_crop = ifelse(grepl("Other", r2$previous_crop), tolower(r2$name_of_other_previous_crop), tolower(r2$previous_crop)),
		previous_crop_residue_perc = as.numeric(r2$prev_crop_residue_perc),
		variety = ifelse(grepl("Other", r2$variety_name), r2$variety_name_other, r2$variety_name),
		variety_type = tolower(trimws(r2$variety_type)),
		land_prep_method = trimws(r2$tillage_method),
		planting_method = trimws(r2$ce_method),
		planting_date = gsub(", ", " ", trimws(r2$sowing_date)),
		seed_rate = r2$seed_amount / plot_ha,
		seed_price = ifelse(!is.na(r2$seed_cost) & !is.na(r2$seed_amount) & r2$seed_amount > 0, r2$seed_cost / r2$seed_amount, NA_real_),
		seed_source = ifelse(grepl("Other", r2$seed_source), r2$seed_source_other, r2$seed_source),
		OM_type = trimws(r2$organic_fert_applied),
		OM_amount = om_kg / plot_ha,
		fertilizer_used = grepl("yes", tolower(r2$apply_minfert)),
		fertilizer_type = gsub(" ", ";", trimws(r2$chem_fert_applied)),
		fertilizer_amount = ifelse(fert_tot_kg > 0, fert_tot_kg / plot_ha, ifelse(grepl("no", tolower(r2$apply_minfert)), 0, NA_real_)),
		N_fertilizer = N_kg / plot_ha,
		P_fertilizer = P_kg / plot_ha,
		K_fertilizer = K_kg / plot_ha,
		S_fertilizer = S_kg / plot_ha,
		Zn_fertilizer = ifelse(znso4_kg > 0, znso4_kg * 0.21 / plot_ha, 0),
		B_fertilizer = ifelse(boron_kg > 0, boron_kg * 0.11 / plot_ha, 0), # Borax ~11% B
		gypsum = gyp_kg / plot_ha,
		irrigated = grepl("yes", tolower(r2$irrigation_done)),
		irrigation_number = as.integer(r2$irrigation_times),
		irrigation_source = irr_src,
		weeding_done = ifelse(is.na(r2$weed_control), NA, grepl("yes", tolower(r2$weed_control))),
		weeding_method = trimws(r2$weed_control_method),
		herbicide_times = as.integer(r2$herbicide_times_applied),
		herbicide_product = r2$herbicide_name,
		herbicide_cost = as.numeric(r2$herbicide_total_cost) / plot_ha,
		insecticide_used = grepl("yes", tolower(r2$insecticide_applied)),
		insecticide_product = r2$insecticide_name,
		fungicide_used = grepl("yes", tolower(r2$fungicide_applied)),
		fungicide_product = r2$fungicide_name,
		harvest_date = gsub(", ", " ", trimws(r2$harvest_date)),
		previous_crop_burnt = ifelse(is.na(r2$crop_residue_burnt), NA, grepl("yes", tolower(r2$crop_residue_burnt))),
		latitude = as.numeric(r2$latitude),
		longitude = as.numeric(r2$longitude),
		elevation = as.numeric(r2$altitude),
		yield = r2$total_production_farm / cult_ha,
		disease_severity = as.character(r2$disease_severity),
		crop_price = as.numeric(r2$current_crop_market_price) / 100, # NPR/quintal -> NPR/kg
		on_farm = TRUE,
		is_survey = TRUE,
		yield_part = "grain",
		yield_isfresh = TRUE,
		geo_from_source = TRUE,
		currency = "NPR"
	)

	# Parse mixed planting_date and harvest_date formats
	parse_mixed_date <- function(x) {
		out <- rep(NA_character_, length(x))
		i <- grepl("^\\d{1,2}-[A-Za-z]{3}-\\d{2}$", x)
		out[i] <- as.character(as.Date(carobiner::eng_months_to_nr(x[i]), format = "%d-%m-%y"))
		i <- grepl("^[A-Za-z]{3} \\d{1,2} \\d{4}$", x)
		out[i] <- as.character(as.Date(carobiner::eng_months_to_nr(x[i]), format = "%m %d %Y"))
		i <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
		out[i] <- as.character(as.Date(x[i], "%d/%m/%Y"))
		i <- grepl("00:00", x)
		out[i] <- as.character(as.Date(x[i], "%d/%m/%Y %H:%M"))
		out
	}
	d$planting_date <- parse_mixed_date(d$planting_date)
	d$harvest_date <- parse_mixed_date(d$harvest_date)
	d$harvest_date[d$harvest_date == "2032-03-27"] <- "2021-03-27"
	dur <- as.numeric(as.Date(d$harvest_date) - as.Date(d$planting_date))
	d$harvest_date[!is.na(dur) & (dur <= 10 | dur >= 366)] <- NA

	# Standardize herbicide_product
	d$herbicide_product <- ifelse(grepl("gold|nomimee|hold|gokd|nomine|nominogol", d$herbicide_product), "bispyribac-sodium", d$herbicide_product)
	d$herbicide_product <- ifelse(grepl("2,4 d|24D|24 D|2,4-D|2,4d|2,4 -D|2 4 D|2-4D|2 4  D|2-4-D|2, 4 D|2.4D|2,4,D|2 4D", d$herbicide_product), "2,4-D", d$herbicide_product)
	unknowns_h <- c(
		"adora", "^1$", "algo", "all mix", "allmix", "angkush", "ankush", "aspirit", "atlantas", "bayer", "bidmar", "blast", "bomb", "caler", "chief", "chips",
		"chit", "cholora", "clear", "cobra", "collin", "crimjin", "cross", "crush", "don't know", "donot know name", "dont know", "dont know name",
		"dont know soil treatment", "dontknowname", "farmer have forgotten", "farmer have forgotten the name", "fighter", "forget", "forgetten",
		"forgot the name", "forgotten", "goldcyps, rugo", "heera", "ifinity", "image", "indian", "isoguard classic", "kaal", "kaiser mix surfactants", "kamaal", "kesar", "keshar", "keshari", "kingfasher", "kirathin",
		"klever", "kross", "liqiid", "liquid", "liquid type", "macho", "marker", "milkwhat", "nit known", "no name", "not knoen", "not known",
		"not specific", "not specific name", "powder", "powder\\(forgotten\\)", "prodetion", "rim jhim", "rimjhim", "rinser", "scrit", "snatch-58",
		"snatch 58", "spider", "spirit", "sprad", "superphosphate", "suprem", "surya", "surya gold", "suryabisham", "t 40", "takashi", "takila",
		"target", "tata", "thiaimine", "tiger", "tonic", "^u$", "^unkown$", "unkown from india", "unkown indian"
	)
	P <- tolower(carobiner::fix_name(trimws(d$herbicide_product)))
	P <- gsub("24d|24 d|2 4 d|2 4d|2,4- d|25d|245|w4d|2,4-D, other", "2,4-D", P)
	P <- gsub("altrazine", "atrazine", P)
	P <- gsub("glyphot|glyphosate \\(pre\\)|total killer|total", "glyphosate", P)
	P <- gsub("pendimethaline|pendimathaline|pendimetalin|pednymethylin|pendimethalin 30%ec", "pendimethalin", P)
	P <- gsub("tilachlor 50% ec", "pretilachlor", P)
	P <- gsub("refix\\( pretilachlor\\)|pretilachlor \\(refix\\)|pretilachlor \\( refix\\)|pretilachlor 50%ec", "pretilachlor", P)
	P <- gsub("sulphosulfuran|sulpho-sulfuran|sulpho-sulphuran|sulfo-sulfuron|sulphosulpharan|sulphosulphurin|sulphushulphurin|sulphosulphurampn|sulphoshulphuran|sulphoshulphurun|sulphoshulphrin 24d|sulphosulpharane|sulpho sulfate|sulpho sulfuran|sulpho sulpharan|sulfofuran|sukphosukpharan|sulphosulfant|sulfosulfuran|sulfosulfourine|sulfosulphuran|sulphosulphuran|sulfoxofuran|sulfoxofudan|tata fateh \\(sulfosulphoron\\)|tattafate and leader", "sulfosulfuron", P)
	P <- gsub("metsulpharan|metsulpharane|metasulphuran", "metsulfuron", P)
	P <- gsub("isoproturan", "isoproturon", P)
	P <- gsub("nominee gold|nominee|nominigold|nimoni gold|knonimy gold", "bispyribac-sodium", P)
	P <- gsub("^2$|^24 d$|^25d$|^2 4 d$|^2,4-d$|^w4d$", "2,4-D", P)
	P <- gsub("sulfoxpfuran \\+ 24,d|sulphoshulphrin 2,4-D|sulfosulfuron, 2,4-D|2,4-D, sulfosulfuron", "sulfosulfuron;2,4-D", P)
	P <- gsub("sulfosulfuron \\(leader\\)|sulfosulfuron \\(lehar\\)|sulfosulfuron \\(brentis\\)|^leader$|^lehar$|^brentis$", "sulfosulfuron", P)
	P <- gsub(paste(unknowns_h, collapse = "|"), "unknown", P)
	P <- gsub("bispyribac-sodium \\+ unknown|bispyribac-sodium unknown", "bispyribac-sodium", P)
	P[P %in% c("2,4-D, other", "2,4 d", "2,4-d")] <- "2,4-D"
	# Exclude insecticide mis-entered in herbicide column
	P[P == "carbofuran"] <- NA
	d$herbicide_product <- trimws(P)

	# Standardize insecticide_product and fungicide_product
	unknowns_i <- c(
		"anti aphid insecticide", "astra", "astra 4", "^bullet$", "bullet 440", "current", "don't know", "dont know", "dont know name",
		"farsha", "fauji", "^forgot$", "forgotten", "katar", "ketop", "kitok", "lara 909", "magic", "nomanigold", "not known",
		"not known \\(got in grant\\)", "rhino", "selcon", "silkon", "superkiller", "^tiger$", "tiger 505"
	)
	P <- tolower(carobiner::fix_name(trimws(d$insecticide_product)))
	P <- gsub("amida chlorobide|amidachlorophide|amidachoropride|imida", "imidacloprid", P)
	P <- gsub("^chloropyriphos$", "chlorpyrifos", P)
	P <- gsub("chloropyriphos cypermethrin", "chlorpyrifos;cypermethrin", P)
	P <- gsub("^cyper$|cypermetgrin|cypermethrine", "cypermethrin", P)
	P <- gsub("thimade|thymade|thymate|thymax", "phorate", P)
	P <- gsub("roger|roget|rogor", "dimethoate", P)
	P <- gsub("feradon|furadan \\(carbofuran\\)", "carbofuran", P)
	P <- gsub(paste(unknowns_i, collapse = "|"), "unknown", P)
	P <- gsub("imidaclopridcloprid|metasystox", "unknown", P)
	P <- gsub("metacil", "lambda-cyhalothrin", P)
	P <- gsub("monocil", "monocrotophos", P)
	P[P == "thiram"] <- NA # fungicide
	d$insecticide_product <- trimws(P)
	d$fungicide_product <- gsub("Dont know|Don't know|Ttt", "unknown", d$fungicide_product)
	d$fungicide_product <- gsub("Thionate", "thiophanate-methyl", d$fungicide_product)

	# Standardize fertilizer_type, OM_type, planting_method, land_prep_method, previous_crop, soil_texture
	d$fertilizer_type <- gsub("Urea", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("MOP", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("Gypsum", "gypsum", d$fertilizer_type)
	d$fertilizer_type <- gsub("Boron", "Borax", d$fertilizer_type)

	d$OM_type <- carobiner::replace_values(
		d$OM_type,
		c("Farm_Yard_Manure", "Farm_Yard_Manure Manure", "Manure Farm_Yard_Manure", "Manure",
		  "Cowdung Manure", "Cowdung", "Manure Cowdung", "Vermicompost", "Green_manure",
		  "Cowdung Farm_Yard_Manure", "Compost"),
		c("farmyard manure", "farmyard manure", "farmyard manure", "farmyard manure",
		  "animal dung", "animal dung", "animal dung", "vermicompost", "green manure",
		  "farmyard manure", "compost"),
		must_have = FALSE
	)

	d$planting_method <- carobiner::replace_values(
		d$planting_method,
		c("Broadcasting", "SurfaceSeeding", "Zero tillage", "Minimum Tillage", "ZeroTillage", "Line sowing after tillage", "LineSowingAfterTillage"),
		c("broadcasting", "direct seeding", "none", "none", "none", "line sowing", "line sowing"),
		must_have = FALSE
	)
	d$land_prep_method <- ifelse(grepl("rotavator", d$land_prep_method), "rotovating",
	                      ifelse(grepl("plough", d$land_prep_method), "ploughing", d$land_prep_method))
	d$land_prep_method <- carobiner::replace_values(
		d$land_prep_method,
		c("No_tillage", "Tyne_cultivator", "Disc_harrow", "Disc_harrow Tyne_cultivator", "Tyne_cultivator Disc_harrow"),
		c("none", "harrowing", "harrowing", "harrowing", "harrowing"),
		must_have = FALSE
	)
	d$previous_crop <- carobiner::replace_values(
		trimws(d$previous_crop),
		c("fallow", "grass", "jai grass", "groundnut + urad", "indianmustard", "masuro", "mungbean", "pigeonpea", "vegetables"),
		c("none", "unknown", "unknown", "groundnut", "mustard", "lentil", "mung bean", "pigeon pea", "vegetable"),
		must_have = FALSE
	)
	d$soil_texture <- carobiner::replace_values(
		d$soil_texture,
		c("Medium/ Loamy", "Light/ Sandy", "Heavy/ Clayey", "Heavy", "Light", "Medium"),
		c("medium", "sand", "clay", "clay", "sand", "medium"),
		must_have = FALSE
	)

	# Replace erroneous municipality coordinates with centroids
	geo <- data.frame(
		adm3 = c("Adarsha Kotwal", "Gulariya", "Gauriganga", "Ghodaghodi", "Kailari", "Lamkichuha", "Khajura", "Subarna", "Suwarna", "Barbardiya", "Rajapur", "Geruwa", "Bhimdutta", "Bhimdatta", "Belauri", "Shuklaphanta", "Lamahi", "Gadhawa", "Baijanath-5", "Duduwa-6", "Pheta", "Punarbas", "Krishnapur", "Adarshkotwal", "Duduwa", "Janaki", "Joshipur", "Badhaiyatal", "Bardghat", "Bhajani", "Gaidhawa", "Hanumannagar Kankalini", "Kapilvastu", "Kotahimai", "Madhuwan", "Madhuwangeruwa", "Mayadevi", "Pratappur", "Ramgram", "Rohini", "Sarawal", "Shuddhodhan", "Yasodhara"),
		long = c(85.155, 81.3324, 80.765, 80.962, 80.786, 81.1498, 81.533, 84.712, 85.043, 81.352, 81.130, 81.246, 80.161, 80.178, 80.358, 80.378, 82.570, 82.533, 81.611, 81.643, 84.947, 80.473, 80.464, 85.1477, 81.707, 81.090, 81.0123, 81.491, 83.7954, 80.980, 83.2761, 86.880, 83.0459, 83.352, 83.301, 83.301, 83.4093, 81.079, 83.664, 83.526, 83.7290, 83.373, 83.489),
		lat = c(26.939, 28.2279, 28.7451, 28.634, 28.606, 28.643, 28.125, 27.235, 26.926, 28.376, 28.421, 28.524, 28.984, 28.984, 28.692, 28.937, 27.881, 27.761, 28.207, 28.008, 27.0052, 28.656, 28.912, 26.963, 28.046, 28.587, 28.572, 28.192, 27.541, 28.497, 27.587, 26.5139, 27.548, 27.441, 27.479, 27.482, 27.6873, 28.608, 27.534, 27.507, 27.502, 27.615, 27.5101)
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	rep_geo <- !is.na(d$long)
	d$longitude[rep_geo] <- d$long[rep_geo]
	d$latitude[rep_geo] <- d$lat[rep_geo]
	d$geo_from_source[rep_geo] <- FALSE
	# Fill NA adm3 coordinates (including 0,0 sentinel)
	na_adm <- is.na(d$adm3) & (is.na(d$longitude) | d$longitude == 0 | is.na(d$latitude) | d$latitude == 0)
	d$longitude[na_adm] <- 81.392
	d$latitude[na_adm] <- 28.413
	d$geo_from_source[na_adm] <- FALSE
	d$long <- d$lat <- NULL

	d$trial_id <- paste(d$hhid, seq_len(nrow(d)), sep = "-")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
