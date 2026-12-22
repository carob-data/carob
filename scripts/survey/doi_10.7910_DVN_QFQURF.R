# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Nature+ Quantitative Baseline Household & Worker Survey, Kenya

In 2023, the Nature Positive Solutions (Nature+) baseline survey was conducted in Kenya, focusing on the Counties of Kisumu, Vihiga, and Kajiado. The study aimed to describe the socio-economic conditions and agricultural systems in these areas, providing a baseline assessment to inform ongoing Nature+ interventions. The survey covered 1,502 smallholder farmer households (752 treated and 750 control) across 25 villages. Data collection employed a two-stage sampling technique and assessed various variables, including socio-economic characteristics, agricultural practices, land use, nutrition, and adoption of Nature+ practices. This data will support the evaluation of Nature+'s impacts on inclusion, poverty reduction, food security, livelihoods, and environmental sustainability. Additionally, the survey included interviews with 1056 workers, covering socio-demographic characteristics, contract types, forced labor, harassment, workplace health and safety, wages, and overtime. All monetary variables are expressed in Kenyan Shilling (KSH).
"

issues <- "
	Some crop records have very small reported crop areas (<0.005 ha) paired with large harvests, producing extreme per-ha rates.
"

notes <- "
	Only household cover, head roster, parcel, and crop production modules (main, minor, and 12-month) are processed.
	Sublocation coordinates were assigned from external georeferencing (geo_from_source = FALSE).
	General pesticide applications (mixing insecticides, fungicides, nematicides, and herbicides) are mapped to biocide_* variables.
	One future interview_date (2030-07-28 for hhid 32320258, tablet clock error in 2023 survey) was set to NA.
	Not processed: _CONVFAC_*.dta, B_selfemployment.dta, C1-C3 parcel labor modules, E_pollination.dta, F1-F2 livestock, G_NPS.dta, H-U socio-economic modules, and Worker/ files.
"

	uri <- "doi:10.7910/DVN/QFQURF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI;KVC",
		publication = NA,
		project = "Nature+",
		carob_date = "2026-03-11",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "_Cover.dta"]
	f2 <- ff[basename(ff) == "A_hhroster_employment.dta"]
	f3 <- ff[basename(ff) == "C_parcelid.dta"]
	f4 <- ff[basename(ff) == "D1_crop_main.dta"]
	f5 <- ff[basename(ff) == "D2_crop_minor.dta"]
	f6 <- ff[basename(ff) == "D3_crop_12m.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)

	# Helper to join multiple non-NA product columns with ";"
	paste_non_na <- function(df, cols) {
		cols <- intersect(cols, names(df))
		if (length(cols) == 0) return(rep(NA_character_, nrow(df)))
		apply(df[, cols, drop = FALSE], 1, function(x) {
			x <- trimws(as.character(x))
			x <- unique(x[!is.na(x) & nzchar(x)])
			if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
		})
	}

	# Household cover
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = as.character(r1$county),
		location = as.character(r1$sublocation),
		hh_size = as.numeric(r1$hhsize),
		interview_date = substr(as.character(r1$surdate), 1, 10),
		survey_year = 2023L
	)
	d1$interview_date[!is.na(d1$interview_date) & d1$interview_date > "2024-01-01"] <- NA_character_

	# Household head demographics from roster (1 row per household)
	r2_head <- r2[toupper(trimws(as.character(r2$relation_head))) == "HEAD", ]
	r2_head <- r2_head[!duplicated(r2_head$hhid), ]
	d2 <- data.frame(
		hhid = as.character(r2_head$hhid),
		sex = tolower(trimws(as.character(r2_head$sex))),
		is_head = TRUE,
		age = as.numeric(r2_head$age),
		education = tolower(trimws(as.character(r2_head$education))),
		weeding_done = grepl("yes", as.character(r2_head$manual_weeding), ignore.case = TRUE),
		weeding_method = ifelse(grepl("yes", as.character(r2_head$manual_weeding), ignore.case = TRUE), "manual", "none"),
		irrigated = grepl("yes", as.character(r2_head$bucket_irrigation), ignore.case = TRUE)
	)
	d2$age[!is.na(d2$age) & d2$age < 12] <- NA_real_

	# Parcel area and household total cropland (ha)
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$parcelid),
		parcel_area = as.numeric(r3$areaha)
	)
	cl_tot <- aggregate(parcel_area ~ hhid, data = d3, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(cl_tot)[2] <- "cropland"

	# Extract crop-season table (cropareaha is already in hectares per codebook)
	extract_season <- function(r, sname, var_col, stype_col, of_use_col, of_col, harv_col) {
		s_pur <- as.numeric(r$seed_pur_kg)
		s_free <- as.numeric(r$seed_free_kg)
		seed_kg <- ifelse(is.na(s_pur) & is.na(s_free), NA_real_, rowSums(cbind(s_pur, s_free), na.rm = TRUE))
		data.frame(
			hhid = as.character(r$hhid),
			field_id = as.character(r$parcelid),
			season = sname,
			crop = tolower(trimws(as.character(r$cropid))),
			variety_code = as.character(r$varietyid),
			variety = as.character(r[[var_col]]),
			intercropped = if ("intercrop" %in% names(r)) grepl("intercrop", as.character(r$intercrop), ignore.case = TRUE) else NA,
			field_size = as.numeric(r$cropareaha),
			variety_type = tolower(trimws(as.character(r[[stype_col]]))),
			seed_kg = seed_kg,
			seed_val = as.numeric(r$seed_value),
			OM_used = grepl("yes", as.character(r[[of_use_col]]), ignore.case = TRUE),
			OM_type = as.character(r[[of_col]]),
			OM_kg = as.numeric(r$orgfert_kg),
			OM_val = as.numeric(r$organicfert_value),
			fertilizer_used = grepl("yes", as.character(r$inorganicfert_use), ignore.case = TRUE),
			fertilizer_type = paste_non_na(r, c("inorganic_fert1", "inorganic_fert2", "inorganic_fert3", "inorganic_fert4")),
			fert_kg = as.numeric(r$inorgfert_kg),
			fert_val = as.numeric(r$inorganic_value),
			biocide_used = grepl("yes", as.character(r$pesticide_use), ignore.case = TRUE),
			biocide_product = paste_non_na(r, c("pesticide1", "pesticide2", "pesticide3", "pesticide4")),
			biocide_val = as.numeric(r$pesticide_value),
			herbicide_used = grepl("yes", as.character(r$herbicide_use), ignore.case = TRUE),
			herbicide_product = paste_non_na(r, c("herbicide1", "herbicide2")),
			herb_kg = if ("herb_kg" %in% names(r)) as.numeric(r$herb_kg) else NA_real_,
			herb_val = if ("herbicide_value" %in% names(r)) as.numeric(r$herbicide_value) else NA_real_,
			harv_kg = as.numeric(r[[harv_col]]),
			sold_kg = as.numeric(r$harvest_sold_kg),
			crop_price = as.numeric(r$unitprice_kg)
		)
	}

	d4 <- extract_season(r4, "main", "crop_variety", "seedtype", "organicfert_use", "organic_fertilizer", "harvest_kgs")
	d5 <- extract_season(r5, "minor", "crop_variety_minor", "seedtype_minor", "organicfert_use_minor", "organic_fertilizer_minor", "harvest_kgs_minor")
	d6 <- extract_season(r6, "12 months", "crop_variety_12m", "seedtype_12m", "organicfert_use_12m", "organic_fertilizer_12m", "harvest_kgs_12m")

	d <- rbind(d4, d5, d6)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, cl_tot, by = "hhid", all.x = TRUE)

	# Sublocation coordinates (geo_from_source = FALSE)
	geo <- data.frame(
		location = c("Vigulu", "Emanda", "Ebunangwe", "Awach", "Emmaloba", "Upper Kadiang'a", "Jimo West", "Mambai", "Agoro East", "Olwalo", "Masana", "Mwitubwi", "Entonet", "Enkariak Ronkena", "Kimana", "Ilmedoti", "Loolopon", "Wanondi", "Olchorro", "Itumbu", "Essunza", "Jimo East", "Imisigiyo"),
		longitude = c(34.647, 34.7138, 34.663, 34.973, 34.5494, 34.8835, 34.894, 34.7845, 35.0352, 34.91789, 34.7075, 34.5740, 37.2939, 37.4799, 37.536, 37.49673, 37.52705, 34.6838, 35.99598, 37.6325, 34.6012, 35.00870, 36.7889),
		latitude = c(0.0160, 0.0336, 0.1029, -0.26731, -0.00232, -0.3382, -0.3228, 0.09409, -0.293, -0.32915, -0.000543, 0.01542, -2.5289, -2.9098, -2.7978, -2.5112, -2.93335, 0.1127, -0.8323, -1.5143, 0.07216, -0.3066, -1.2807)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d <- d[!is.na(d$location), ]

	# Compute per-ha rates and unit prices (field_size is already in ha)
	d$field_size[!is.na(d$field_size) & d$field_size <= 0] <- NA_real_
	ok_a <- !is.na(d$field_size)
	d$yield <- ifelse(ok_a & !is.na(d$harv_kg), d$harv_kg / d$field_size, NA_real_)
	d$yield_marketable <- ifelse(ok_a & !is.na(d$sold_kg), d$sold_kg / d$field_size, NA_real_)
	d$crop_amount_sold <- d$sold_kg
	d$seed_price <- ifelse(!is.na(d$seed_val) & !is.na(d$seed_kg) & d$seed_kg > 0, d$seed_val / d$seed_kg, NA_real_)
	d$seed_rate <- ifelse(ok_a & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_price <- ifelse(!is.na(d$fert_val) & !is.na(d$fert_kg) & d$fert_kg > 0, d$fert_val / d$fert_kg, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a & !is.na(d$fert_kg), d$fert_kg / d$field_size, NA_real_)
	d$OM_price <- ifelse(!is.na(d$OM_val) & !is.na(d$OM_kg) & d$OM_kg > 0, d$OM_val / d$OM_kg, NA_real_)
	d$OM_amount <- ifelse(ok_a & !is.na(d$OM_kg), d$OM_kg / d$field_size, NA_real_)
	d$biocide_cost <- ifelse(ok_a & !is.na(d$biocide_val), d$biocide_val / d$field_size, NA_real_)
	d$herbicide_price <- ifelse(!is.na(d$herb_val) & !is.na(d$herb_kg) & d$herb_kg > 0, d$herb_val / d$herb_kg, NA_real_)
	d$herbicide_amount <- ifelse(ok_a & !is.na(d$herb_kg), d$herb_kg / d$field_size, NA_real_)

	# Remove working columns
	d$harv_kg <- d$sold_kg <- d$seed_kg <- d$seed_val <- d$fert_kg <- d$fert_val <- NULL
	d$OM_kg <- d$OM_val <- d$biocide_val <- d$herb_kg <- d$herb_val <- NULL

	# Standardize crop names
	d$crop <- carobiner::replace_values(d$crop,
		c("banana (ripe)", "banana (cooking)", "groundnut/peanut", "bean", "french beans",
		  "bambara bean", "indigenous vegetables", "sweet potato", "cowpea leaves",
		  "lime/lemon", "beetroots", "pepper (bell)", "brinjals (biringanya)",
		  "butter nuts", "capsicum (hoho)", "arrow roots", "cocoyam",
		  "commercial grass/pasture", "corriander", "custard apple (matomoko)",
		  "dolicos (njahi)", "green grams", "guavas", "irish potato", "jack fruit",
		  "macademia", "maize fodder", "maize green", "mangoes", "nappier grass",
		  "orange/tangerine", "other perennial crops", "other pulses", "other pulses, nuts", "other tree crops",
		  "nuts", "pawpaw/papaya", "pearl millet (mawele)", "peas green",
		  "pigeon pea (mbaazi)", "pumpkin leaves", "sesame seeds",
		  "sorghum/guinea corn", "tomatoes", "tree tomato", "unknown, nuts"),
		c("banana", "banana", "groundnut", "common bean", "common bean",
		  "bambara groundnut", "vegetable", "sweetpotato", "cowpea",
		  "lemon", "beetroot", "bell pepper", "eggplant",
		  "squash", "bell pepper", "taro", "taro",
		  "pasture", "coriander", "cherimoya",
		  "lablab", "mung bean", "guava", "potato", "jackfruit",
		  "macadamia nut", "forage maize", "maize", "mango", "napier grass",
		  "orange", "unknown", "pulse", "pulse", "unknown",
		  "groundnut", "papaya", "pearl millet", "pea",
		  "pigeon pea", "pumpkin", "sesame",
		  "sorghum", "tomato", "tomato", "groundnut"),
		must_have = FALSE
	)

	# Standardize fertilizer_type tokens
	d$fertilizer_type <- sapply(d$fertilizer_type, function(s) {
		if (is.na(s)) return(NA_character_)
		toks <- trimws(unlist(strsplit(s, ";")))
		toks <- carobiner::replace_values(toks,
			c("Urea", "SA", "D.compound", "S.compound", "Super D", "Lime",
			  "Foliar feeds", "Yara and other blended brands"),
			c("urea", "DAS", "D-compound", "S-compound", "DSP", "lime",
			  "foliar", "unknown"),
			must_have = FALSE
		)
		paste(unique(toks), collapse = ";")
	}, USE.NAMES = FALSE)

	# Standardize OM_type
	d$OM_type <- carobiner::replace_values(trimws(d$OM_type),
		c("Animal waste", "Plant waste", "Peat", "A combination"),
		c("animal dung", "crop residue", "peat/muck", "unknown"),
		must_have = FALSE
	)

	# Standardize herbicide active ingredients
	d$herbicide_product <- sapply(d$herbicide_product, function(s) {
		if (is.na(s)) return(NA_character_)
		toks <- trimws(unlist(strsplit(s, ";")))
		toks <- carobiner::replace_values(toks,
			c("Kausha 480SL", "ROUNDUP TURBO SL 450", "Roundup Pro", "Roundup (18% conc)",
			  "GUARDIAN MAX", "Vanguish", "Confront", "ATLANTIS MAX OD 37.5",
			  "Maguguma", "Topsite", "Kamex", "weedar 64", "Plateau", "Maize pro",
			  "SENCOR SC 480", "ARSENAL", "Envy 2,4-D", "Escort"),
			c("glyphosate", "glyphosate", "glyphosate", "glyphosate",
			  "acetochlor", "dicamba", "triclopyr choline", "mesosulfuron-methyl;iodosulfuron-methyl-sodium",
			  "atrazine", "diuron;imazapyr", "diuron", "2,4-D", "imazapic", "atrazine;s-metolachlor",
			  "metribuzin", "imazapyr", "2,4-D", "metsulfuron"),
			must_have = FALSE
		)
		toks <- unique(unlist(strsplit(toks, ";")))
		paste(toks, collapse = ";")
	}, USE.NAMES = FALSE)

	# Clean biocide_product ("Don’t know" -> "unknown")
	d$biocide_product <- sapply(d$biocide_product, function(s) {
		if (is.na(s)) return(NA_character_)
		toks <- trimws(tolower(unlist(strsplit(s, ";"))))
		toks[grepl("don.?t know", toks)] <- "unknown"
		paste(unique(toks), collapse = "; ")
	}, USE.NAMES = FALSE)

	d$country <- "Kenya"
	d$currency <- "KES"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- paste(d$hhid, d$field_id, gsub(" ", "_", d$season), sep = "-")
	d$season <- NULL

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "sorghum", "pearl millet", "finger millet", "rice", "wheat", "barley")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "cowpea", "groundnut", "bambara groundnut", "mung bean", "pigeon pea", "lablab", "pea", "soybean", "sesame", "sunflower", "cotton", "coffee", "macadamia nut", "coriander", "pulse")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "beetroot", "carrot", "taro")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "kale", "spinach", "tea", "amaranth", "managu")] <- "leaves"
	d$yield_part[d$crop %in% c("avocado", "banana", "plantain", "bell pepper", "chili pepper", "cherimoya", "eggplant", "guava", "jackfruit", "lemon", "mango", "okra", "orange", "papaya", "passion fruit", "pumpkin", "squash", "tomato", "watermelon")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("pasture", "napier grass", "forage maize")] <- "aboveground biomass"
	d$yield_isfresh <- TRUE

	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
