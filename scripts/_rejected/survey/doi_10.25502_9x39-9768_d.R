# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Areas are only given in whole hectares. The area is 0 for 91% of the crop records of the main season
# (3,714 of 4,054), and the harvest does not increase with the area. There are no usable yields or rates per ha.

## NEW VARIABLES
# (none)

carob_script <- function(path) {

"
HumidTropic Baseline and Impact assessment of CIALCA project in Burundi

'IITA is implementing a baseline survey of Humid Tropic program in Rwanda, Congo and Burundi. The survey will serve not only as the baseline against which the HumidTropic program could be evaluated but will also serve as avenue to evaluate the impact of CIALCA project implemented since 2006 in the same area. The idea is to go back to some of the farmers that were interviewed in 2006 and see changes that have happened in their agricultural livelihoods and wellbeing after about 8 years of CIALCA implementation. 

The objectives of this activity were: (1) to insure that the households surveyed in 2006 are still living in their respective villages and are available for the survey in preparation. (2) To identify a group of about 12 farmers that are supposed to know CIALCA technologies so that they participate in Focus Group Discussions to be organised at the village level.'
"

issues <- "
	crop_area_ha is 0 on most rows, so many harvests have no yield; 0 treated as not recorded.
	Extreme banana yield 1e11 kg/ha kept as recorded (likely unit/entry error).
	A few household place-name spellings conflict across district codes; modal cleaned commune name kept.
	input_use.csv has no season label (short rains are explicit); left as season NA.
	Yield moisture not stated; yield_isfresh TRUE when fresh harvest used, FALSE when dry.
	No publication DOI in the deposit.
"

notes <- "
	Humidtropics / CIALCA baseline, Burundi. Plot production from input_use.csv and input_short_rainy_season.csv.
	Village_Sun_colline is the household ID (matches HHID in hh_compostion_characteristic.csv), not a village code.
	Place names and demographics come from the household file; district codes map to communes Mugina, Giheta, Mutaho, Kirundo, Busoni, Bugendana, Nyabiraba.
	Yield uses fresh kg when T_harvst_fresh > 0, else dry kg, divided by crop_area_ha when area > 0.
	Elemental N/P/K computed only for urea, DAP, and CAN; generic NPK leaves nutrients NA.
	Crop residues and household refuse map to OM_type crop residue / unknown; Animal manure to farmyard manure.
	Livestock heads stored in long (hhid, animal, heads). Coordinates are commune centroids (geo_from_source = FALSE).
	Not processed: crop_harvestd_utilizatn.csv and utilzationshortrainyseason.csv (sales/consumption; would double-count harvests).
	Not processed: agricultural_activities, asset_roaster*, comments, communal_property_resources, credit_source.
	Not processed: fruit_beverages, household_diseases, meat_animalproducts, staple_food, vegetable_fat_others, month_food_scarcity.
	Not processed: nonfood_items*, other_income, improved_crop_management, improved_crop_varieties, ipm, platform_type, warrantage_use.
	Not processed: land_use_management* (parcel soil conservation; link to plot ids unclear).
	Not processed: Seed cost, hired labour cost (currency unstated), fertilizer specify-fields, decision-maker columns.
	Not processed: All *_metadata.csv documentation files.
"

	uri <- "doi:10.25502/9x39-9768/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "HumidTropics; CIALCA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55
	)

	f1 <- ff[basename(ff) == "input_use.csv"]
	f2 <- ff[basename(ff) == "input_short_rainy_season.csv"]
	f3 <- ff[basename(ff) == "hh_compostion_characteristic.csv"]
	f4 <- ff[basename(ff) == "livestock_ownership.csv"]

	na_str <- c("", "NA", "N/A")
	# Main-season plot input and harvest module (no season label)
	r1 <- read.csv(f1, na.strings = na_str)
	# Short-rains plot input and harvest module
	r2 <- read.csv(f2, na.strings = na_str)
	# Household demographics and place names
	r3 <- read.csv(f3, na.strings = na_str)
	# Livestock ownership by species
	r4 <- read.csv(f4, na.strings = na_str)

	map_crop <- function(x) {
		z <- tolower(trimws(x))
		out <- z
		out[z %in% c("beans", "bean")] <- "common bean"
		out[z %in% c("sweet banana", "banana")] <- "banana"
		out[z %in% c("potatoes", "potato")] <- "potato"
		out[z %in% c("sweet potatoes", "sweet potato")] <- "sweetpotato"
		out[z == "field peas"] <- "pea"
		out[z == "caffee"] <- "coffee"
		out[z == "egg plant"] <- "eggplant"
		out[z %in% c("tomatoes", "tomato")] <- "tomato"
		out[z %in% c("letuce", "lettuce")] <- "lettuce"
		out[z %in% c("peper", "pepper", "black pepper")] <- "chili pepper"
		out[z %in% c("sugar cane", "sugarcane")] <- "sugarcane"
		out[z %in% c("tef", "teff")] <- "teff"
		out[z %in% c("mango", "mangoes")] <- "mango"
		out[z %in% c("", "na", "others", "other", "wood", "firewood", "forages", "leaves")] <- NA_character_
		out
	}
	yield_part_of <- function(crop) {
		out <- rep(NA_character_, length(crop))
		out[crop %in% c("maize", "sorghum", "rice", "teff")] <- "grain"
		out[crop %in% c("common bean", "pea", "groundnut", "cowpea", "coffee")] <- "seed"
		out[crop %in% c("cassava", "sweetpotato")] <- "roots"
		out[crop == "potato"] <- "tubers"
		out[crop %in% c("banana", "tomato", "eggplant", "pear", "mango", "chili pepper", "orange", "pumpkin")] <- "fruit"
		out[crop %in% c("cabbage", "tea", "lettuce", "tobacco", "amaranth")] <- "leaves"
		out[crop == "onion"] <- "bulbs"
		out[crop == "sugarcane"] <- "stems"
		out[crop == "wheat"] <- "grain"
		out[crop == "soybean"] <- "seed"
		out[crop == "yam"] <- "tubers"
		out[crop == "oil palm"] <- "fruit"
		out
	}

	# Build a plot table from either season module
	make_plots <- function(hhid, parcel, plt, crop_raw, area, system, vtype, pct,
		seed_own, seed_buy, fert1, q1, fert2, q2, om, omq, pest, herb,
		stress_raw, residue, dry, fresh, season) {
		crop <- map_crop(crop_raw)
		area <- as.numeric(area)
		area[is.na(area) | area <= 0] <- NA_real_
		dry <- as.numeric(dry)
		fresh <- as.numeric(fresh)
		use_fresh <- !is.na(fresh) & fresh > 0
		kg <- ifelse(use_fresh, fresh, dry)
		yld <- ifelse(!is.na(area) & !is.na(kg), kg / area, NA_real_)
		yfresh <- ifelse(use_fresh & !is.na(yld), TRUE, ifelse(!is.na(dry) & dry > 0 & !is.na(yld), FALSE, NA))

		# Fertilizer nutrients (kg/ha) for urea, DAP, CAN only
		lab <- function(t) {
			t <- trimws(as.character(t))
			out <- rep(NA_character_, length(t))
			out[t == "UREA"] <- "urea"
			out[t == "Diammonium Phosphate (DAP)"] <- "DAP"
			out[t == "Calcium Ammonium nitrate (CAN)"] <- "CAN"
			out[t == "NPK"] <- "NPK"
			out
		}
		n_frac <- function(t) {
			t <- trimws(as.character(t))
			ifelse(t == "UREA", 0.46, ifelse(t == "Diammonium Phosphate (DAP)", 0.18,
				ifelse(t == "Calcium Ammonium nitrate (CAN)", 0.26, NA_real_)))
		}
		p_frac <- function(t) {
			t <- trimws(as.character(t))
			ifelse(t == "Diammonium Phosphate (DAP)", 0.201,
				ifelse(t %in% c("UREA", "Calcium Ammonium nitrate (CAN)"), 0, NA_real_))
		}
		q1 <- as.numeric(q1); q2 <- as.numeric(q2)
		q1[is.na(q1)] <- 0; q2[is.na(q2)] <- 0
		none1 <- is.na(fert1) | trimws(fert1) %in% c("", "No fertilizer")
		none2 <- is.na(fert2) | trimws(fert2) %in% c("", "No fertilizer")
		known <- function(t) trimws(as.character(t)) %in% c("UREA", "Diammonium Phosphate (DAP)",
			"Calcium Ammonium nitrate (CAN)", "No fertilizer", "") | is.na(t)
		blocked <- (!none1 & !known(fert1)) | (!none2 & !known(fert2))
		N <- ifelse(blocked, NA_real_, 0)
		P <- ifelse(blocked, NA_real_, 0)
		K <- ifelse(blocked, NA_real_, 0)
		ok_a <- !is.na(area)
		addN <- ifelse(ok_a, q1 * n_frac(fert1) / area, 0) + ifelse(ok_a, q2 * n_frac(fert2) / area, 0)
		addP <- ifelse(ok_a, q1 * p_frac(fert1) / area, 0) + ifelse(ok_a, q2 * p_frac(fert2) / area, 0)
		addN[is.na(addN)] <- 0; addP[is.na(addP)] <- 0
		N[!blocked] <- addN[!blocked]
		P[!blocked] <- addP[!blocked]
		t1 <- lab(fert1); t2 <- lab(fert2)
		ft <- ifelse(!is.na(t1) & !is.na(t2) & t1 != t2, paste(t1, t2, sep = "; "),
			ifelse(!is.na(t1), t1, t2))
		ft[none1 & none2] <- "none"

		om_src <- trimws(as.character(om))
		om_type <- rep(NA_character_, length(om_src))
		om_type[om_src == "Compost"] <- "compost"
		om_type[om_src == "Animal manure"] <- "farmyard manure"
		om_type[om_src == "Crop residues"] <- "crop residue"
		om_type[om_src %in% c("Household refuse", "Others", "Biomass transfer")] <- "unknown"
		use_om <- !is.na(omq) & as.numeric(omq) > 0 & !(om_src %in% c("Natural fallow", "Improved fallow"))
		om_type[!use_om] <- NA_character_

		sys <- trimws(as.character(system))
		intercrop_type <- ifelse(sys == "Intercropping" | sys == "Interncropping", "mixed",
			ifelse(sys == "Monocropping", NA_character_, NA_character_))

		seed_kg <- rowSums(cbind(as.numeric(seed_own), as.numeric(seed_buy)), na.rm = TRUE)
		seed_kg[is.na(seed_own) & is.na(seed_buy)] <- NA_real_
		seed_rate <- ifelse(!is.na(seed_kg) & seed_kg > 0 & !is.na(area), seed_kg / area, NA_real_)

		vt <- tolower(trimws(vtype))
		vt[vt %in% c("", "na")] <- NA_character_
		vt[vt == "local"] <- "landrace"

		stress_map <- c(
			"Diseases" = "disease", "Drought" = "drought", "Insects pest" = "pests",
			"Insect pests" = "pests", "Low soil fertility" = "nutrient deficiency",
			"No stress" = "none", "Others" = "other", "Other, specify" = "other",
			"Rodents" = "rodents", "Water logging" = "excess water"
		)
		stress <- unname(stress_map[trimws(stress_raw)])

		res <- trimws(as.character(residue))
		res_m <- rep(NA_character_, length(res))
		res_m[res == "Left on the field for grazing animals"] <- "grazed"
		res_m[res == "Left on the field to decompose"] <- "left to decompose"
		res_m[res == "Removed from field to use as cooking fuel"] <- "fuel"
		res_m[res == "Removed from the field and fed to animal"] <- "fed to animals"
		res_m[res == "Removed from the field and put in compost"] <- "composted"
		res_m[res == "Sold"] <- "sold"
		res_m[grepl("^other", res, ignore.case = TRUE)] <- "other"

		keep <- !is.na(crop) & (
			!is.na(area) | (!is.na(dry) & dry > 0) | (!is.na(fresh) & fresh > 0) |
			(!is.na(q1) & q1 > 0) | (!is.na(q2) & q2 > 0) | use_om
		)

		data.frame(
			hhid = as.character(hhid[keep]),
			plot_id = paste(parcel[keep], plt[keep], sep = "-"),
			crop = crop[keep],
			season = season[keep],
			variety_type = vt[keep],
			field_size = area[keep],
			intercrop_type = intercrop_type[keep],
			fertilizer_type = ft[keep],
			N_fertilizer = N[keep],
			P_fertilizer = P[keep],
			K_fertilizer = K[keep],
			OM_used = use_om[keep],
			OM_type = om_type[keep],
			OM_amount = ifelse(use_om[keep] & !is.na(area[keep]), as.numeric(omq[keep]) / area[keep],
				ifelse(use_om[keep], NA_real_, 0)),
			seed_rate = seed_rate[keep],
			herbicide_used = ifelse(!is.na(herb[keep]), as.numeric(herb[keep]) > 0, NA),
			biocide_used = ifelse(!is.na(pest[keep]), as.numeric(pest[keep]) > 0, NA),
			stress = stress[keep],
			previous_crop_residue_management = res_m[keep],
			yield = yld[keep],
			yield_part = yield_part_of(crop[keep]),
			yield_isfresh = yfresh[keep]
		)
	}

	d1 <- make_plots(r1$Village_Sun_colline, r1$Parcl_id, r1$Plt_id, r1$crops_grown,
		r1$crop_area_ha, r1$Cropping_system, r1$Crop_variety, r1$Percent_area,
		r1$Qty_seed_own_kg, r1$Qty_seed_purchs_kg, r1$Inorg_fert1_used, r1$Qty_fert_kg,
		r1$Inorg_fert2_used, r1$Qty_fert2_used, r1$organic_input_type, r1$Qty_organic_input_used_kg,
		r1$Qty_pesticdes, r1$Qty_herb, r1$Strs_pest_disease, r1$Use_crop_residue,
		r1$T_harvst_dry, r1$T_harvst_fresh, rep(NA_character_, nrow(r1)))
	d2 <- make_plots(r2$Village_Sun_colline, r2$parcell_id, r2$plott_id, r2$crops_grwn,
		r2$Crops_area, r2$Cropn_systm, r2$Crop_varieties, r2$percent_areas,
		r2$Qty_seed_ownd, r2$Qty_seed_purchsd, r2$inorganc_fert1_type, r2$Qty_fert1_use,
		r2$inorganic_fert2_typ, r2$Qty_fert2_use, r2$organic_inpt_type, r2$Qty_organic_inpt_use,
		r2$Qty_pestcde, r2$Qty_herbcdes, r2$stres_pest_disease, r2$crop_residue,
		r2$T_harvt_dry, r2$T_harvt_fresh, rep("short rains", nrow(r2)))
	d_crop <- rbind(d1, d2)

	# Household place names (modal cleaned name per hhid) and demographics
	canon_adm2 <- function(x) {
		y <- tolower(trimws(x))
		out <- rep(NA_character_, length(y))
		out[y %in% c("mugina")] <- "Mugina"
		out[y %in% c("giheta", "gihet")] <- "Giheta"
		out[y %in% c("mutaho")] <- "Mutaho"
		out[y %in% c("kirundo", "kirundi", "kirindo")] <- "Kirundo"
		out[y %in% c("busoni", "musoni")] <- "Busoni"
		out[y %in% c("bugendana")] <- "Bugendana"
		out[y %in% c("nyabiraba", "nyabirabaa")] <- "Nyabiraba"
		out[y %in% c("nyarusange")] <- "Nyarusange"
		out[y %in% c("nyabihanga")] <- "Nyabihanga"
		out[y %in% c("muyange")] <- "Muyange"
		out
	}
	mode_name <- function(x) {
		x <- x[!is.na(x) & x != ""]
		if (!length(x)) return(NA_character_)
		names(sort(table(x), decreasing = TRUE))[1]
	}
	# Plot tables key on Village_Sun_colline (matches HHID on ~97% of household rows)
	r3$hhid <- as.character(r3$Village_Sun_colline)
	r3$adm2_c <- canon_adm2(r3$DistrictCefferieCommune)
	# Fall back to modal commune for each district code when place-name spelling is missing
	code_adm2 <- c("1" = "Mugina", "2" = "Giheta", "3" = "Mutaho", "4" = "Kirundo",
		"5" = "Busoni", "6" = "Bugendana", "7" = "Nyabiraba")
	miss_adm2 <- is.na(r3$adm2_c)
	r3$adm2_c[miss_adm2] <- unname(code_adm2[as.character(r3$District_Cefferie_Commune[miss_adm2])])
	r3$adm3_c <- carobiner::fix_name(trimws(r3$SectorGroupmentZone), "title")
	r3$loc_c <- carobiner::fix_name(trimws(r3$VillageSun_colline), "title")
	d_place <- aggregate(cbind(adm2_c, adm3_c, loc_c) ~ hhid, r3, mode_name)
	names(d_place) <- c("hhid", "adm2", "adm3", "location")

	hh_type <- tolower(trimws(r3$HH_type))
	gend <- rep(NA_character_, length(hh_type))
	gend[grepl("female", hh_type)] <- "female"
	gend[grepl("male headed", hh_type)] <- "male"
	d_hh <- data.frame(
		hhid = r3$hhid,
		farmer_gender = gend,
		farmland = as.numeric(r3$Farmsize),
		credit_access = ifelse(tolower(trimws(r3$Hhd_recv_credt)) == "yes", TRUE,
			ifelse(tolower(trimws(r3$Hhd_recv_credt)) == "no", FALSE, NA)),
		cooperative_member = ifelse(!is.na(r3$No_Association) & as.numeric(r3$No_Association) > 0, TRUE,
			ifelse(!is.na(r3$No_Association) & as.numeric(r3$No_Association) == 0, FALSE, NA))
	)
	d_hh$farmland[!is.na(d_hh$farmland) & d_hh$farmland > 100] <- NA_real_
	d_hh <- d_hh[!duplicated(d_hh$hhid), ]
	d_hh <- merge(d_hh, d_place, by = "hhid", all = TRUE)

	# Commune centroids (GADM level 2)
	d_geo <- data.frame(
		adm2 = c("Mugina", "Giheta", "Mutaho", "Kirundo", "Busoni", "Bugendana", "Nyabiraba", "Nyabihanga"),
		adm1 = c("Cibitoke", "Gitega", "Gitega", "Kirundo", "Kirundo", "Gitega", "Bujumbura Rural", "Mwaro"),
		latitude = c(-2.820, -3.380, -3.150, -2.585, -2.520, -3.250, -3.420, -3.450),
		longitude = c(29.150, 29.950, 29.850, 30.100, 30.220, 29.880, 29.420, 29.700)
	)
	d_hh <- merge(d_hh, d_geo, by = "adm2", all.x = TRUE)
	# Unmatched communes use Burundi country centroid
	miss_geo <- is.na(d_hh$latitude) | is.na(d_hh$longitude)
	d_hh$latitude[miss_geo] <- -3.3731
	d_hh$longitude[miss_geo] <- 29.9189
	d_hh$geo_from_source <- FALSE
	d_hh$geo_uncertainty <- ifelse(miss_geo, 100000, 15000)
	d_hh$geo_source <- ifelse(miss_geo, "country centroid", "GADM commune centroid")

	d <- merge(d_hh, d_crop, by = "hhid", all.y = TRUE)
	d$country <- "Burundi"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- as.character(seq_len(nrow(d)))

	# Livestock long table
	anim_map <- c(
		"Cattle" = "cattle", "Goats" = "goat", "Donkeys" = "donkey", "Horses" = "horse",
		"Sheep" = "sheep", "Pigs" = "pig", "Guinea Pigs" = "guinea pig", "Rabbits" = "rabbit",
		"Chicken" = "chicken", "Turkeys" = "turkey", "Ducks" = "duck",
		"Guinea Fowls" = "guinea fowl", "Geese" = "goose", "Pigeons" = "pigeon"
	)
	k4 <- !is.na(r4$Village_Sun_colline) & r4$Livestock_id %in% names(anim_map)
	dlong <- data.frame(
		hhid = as.character(r4$Village_Sun_colline[k4]),
		animal = unname(anim_map[r4$Livestock_id[k4]]),
		heads = as.numeric(r4$T_owned_now[k4])
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads > 0 & dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
