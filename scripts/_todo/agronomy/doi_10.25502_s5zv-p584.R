# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plot_type: experimental plot category ("n2africa" or "farmer").
# staking_method: staking method recorded for that plot.
# stake_density: number of stakes per hectare (converted from 2 x 2 m count * 2500).
# plant_survival: survival class (e.g. 75-100%).


carob_script <- function(path) {

"
N2Africa focal adapt trial - Uganda, 2015, season I climbing bean

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	Nine control plots have area_of_control_plot documented as \"m\" while values look like areas; omitted.
	One record lists district Kampala with coordinates in Kapchorwa; kept as recorded.
"

notes <- "
	N2Africa focal adapt climbing-bean trial in Uganda (Kabale, Kanungu, Kapchorwa), season I 2015; N2Africa and farmer plots as separate rows.
	Two general.csv rows coded ethiopia/nigeria despite Ugandan districts set to Uganda; duplicate farm_ids deduplicated with unique(d).
	Own-plot areas converted from acres to m2 where unit is \"acre\"; fertilizer \"other\" mapped to \"unknown\"; intercrops standardized.
	Field GPS coordinates used as recorded (negative latitudes in Kabale/Kanungu south of equator); sector_ward stored in location unsplit.
	Missing: Grain/biomass yield, fertilizer amounts (N/P/K left NA except \"none\" = 0), current-season inoculant, irrigated, and planting/harvest dates are not reported.
	Not processed: experiment.csv: stake lengths and plants per stake (5 subsamples), plot width/length, soil depth/drainage/slope, control-plot size, previous-season fert.
	Not processed: general.csv household fields; labour_income_and_assets.csv, land_crops_and_livestock.csv, nutrition.csv; empty production.csv and production_constraints.csv.
"

	uri <- "doi:10.25502/s5zv-p584"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = "on-farm demonstration: N2Africa plot and farmer legume plot",
		data_type = "on-farm experiment",
		treatment_vars = "plot_type",
		response_vars = "plant_survival",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "experiment.csv"]
	f2 <- ff[basename(ff) == "general.csv"]
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))

	loc <- carobiner::fix_name(r2$sector_ward, "title")
	loc[which(loc == "")] <- NA
	g <- data.frame(
		trial_id = as.character(r2$farm_id),
		country = "Uganda",
		adm2 = carobiner::fix_name(r2$lga_district_woreda, "title"),
		location = loc,
		farmer_gender = tolower(trimws(r2$gender_of_farmer))
	)
	g <- g[!duplicated(g$trial_id), ]

	ft <- trimws(r1$mineral_fertilizer_type)
	ft[which(tolower(ft) == "none")] <- "none"
	ft[which(tolower(ft) == "dap")] <- "DAP"
	ft[which(tolower(ft) == "tsp")] <- "TSP"
	ft[which(tolower(ft) == "npk")] <- "NPK"
	ft[which(tolower(ft) == "other")] <- "unknown"
	prev <- tolower(gsub("_", " ", trimws(r1$crop_1_previous_season)))
	prev <- carobiner::replace_values(prev,
		c("bush bean", "climbing bean", "irish potato", "maize", "banana", "millet", "sorghum", "coffee", "cassava", "cowpea", "sweet potato"),
		c("common bean", "common bean", "potato", "maize", "banana", "millet", "sorghum", "coffee", "cassava", "cowpea", "sweetpotato"),
		FALSE)
	known <- c("common bean", "potato", "maize", "banana", "millet", "sorghum", "coffee", "cassava", "cowpea", "sweetpotato")
	prev[which(!prev %in% known)] <- NA

	clean_ic <- function(x, flag) {
		out <- rep("none", length(x))
		for (i in seq_along(x)) {
			if (is.na(flag[i]) || flag[i] != "y") next
			if (is.na(x[i]) || trimws(x[i]) == "") { out[i] <- "unknown"; next }
			toks <- tolower(strsplit(trimws(x[i]), "\\s+")[[1]])
			toks <- carobiner::replace_values(toks,
				c("bush_bean", "pigeon_pea", "other"),
				c("common bean", "pigeon pea", NA_character_), FALSE)
			toks <- unique(toks[!is.na(toks) & toks != ""])
			out[i] <- if (length(toks) > 0) paste(toks, collapse = "; ") else "unknown"
		}
		out
	}
	ic <- clean_ic(r1$with_which_crops_did_the_farmer_intercrop_n2a_plot, r1$intercropping_n2a_plot)

	n2 <- data.frame(
		trial_id = as.character(r1$farm_id),
		plot_id = "n2africa",
		treatment = "n2africa",
		plot_type = "n2africa",
		crop = "common bean",
		intercropped = r1$intercropping_n2a_plot == "y",
		intercrops = ic,
		variety_type = "climbing bean",
		variety = trimws(r1$legume_variety),
		fertilizer_type = ft,
		plot_area = r1$area_of_n2africa_plot.m2,
		row_spacing = r1$row_spacing_n2africa_plot.cm,
		plant_spacing = r1$plant_spacing_n2africa_plot.cm,
		latitude = r1$gps_latitude_fld.decimal_degrees,
		longitude = r1$gps_longitude_fld.decimal_degrees,
		elevation = r1$gps_altitude_fld.m,
		previous_crop = prev,
		staking_method = trimws(r1$which_staking_method_did_the_farmer_use_n2a_plot),
		stake_density = r1$number_of_stakes_on_2x2_m_n2africa_plot * 2500,
		plant_survival = trimws(r1$plant_survival_n2africa_plot)
	)
	n2$variety[which(n2$variety == "")] <- NA
	n2$staking_method[which(n2$staking_method == "")] <- NA
	n2$plant_survival[which(n2$plant_survival == "")] <- NA
	n2$row_spacing[which(n2$row_spacing == 0)] <- NA
	n2$plant_spacing[which(n2$plant_spacing == 0)] <- NA

	own_crop <- tolower(trimws(r1$which_legume_species_did_the_farmer_plant))
	vtype <- ifelse(own_crop == "bush_bean", "bush bean",
		ifelse(own_crop == "climbing_bean", "climbing bean", NA_character_))
	unit <- tolower(trimws(r1$unit_of_own_legume_plot_area))
	own_m2 <- rep(NA_real_, nrow(r1))
	i_m <- which(unit == "meter_squa")
	i_a <- which(unit == "acre")
	own_m2[i_m] <- r1$area_of_own_legume_plot[i_m]
	own_m2[i_a] <- r1$area_of_own_legume_plot[i_a] * 4046.8564224
	ic2 <- clean_ic(r1$with_which_crops_did_the_farmer_intercrop_own_legume_plot, r1$intercropping_own_legume_plot)
	own <- data.frame(
		trial_id = as.character(r1$farm_id),
		plot_id = "farmer",
		treatment = "farmer",
		plot_type = "farmer",
		crop = ifelse(own_crop %in% c("bush_bean", "climbing_bean"), "common bean", NA_character_),
		intercropped = r1$intercropping_own_legume_plot == "y",
		intercrops = ic2,
		variety_type = vtype,
		variety = trimws(r1$which_legume_variety_did_the_farmer_plant),
		fertilizer_type = NA_character_,
		plot_area = own_m2,
		row_spacing = r1$row_spacing_own_legume_plot_cm.cm,
		plant_spacing = r1$plant_spacing_own_legume_plot_cm.cm,
		latitude = r1$gps_latitude_fld.decimal_degrees,
		longitude = r1$gps_longitude_fld.decimal_degrees,
		elevation = r1$gps_altitude_fld.m,
		previous_crop = NA_character_,
		staking_method = trimws(r1$which_staking_method_did_the_farmer_use_own_legume_plot),
		stake_density = r1$number_of_stakes_on_2x2_m_own_legume_plot * 2500,
		plant_survival = trimws(r1$plant_survival_own_legume_plot)
	)
	own$variety[which(own$variety == "")] <- NA
	own$staking_method[which(own$staking_method == "")] <- NA
	own$plant_survival[which(own$plant_survival == "")] <- NA
	own$row_spacing[which(own$row_spacing == 0)] <- NA
	own$plant_spacing[which(own$plant_spacing == 0)] <- NA
	planted <- which(r1$did_the_farmer_plant_his_her_own_legume == "y")
	d <- rbind(n2, own[planted, ])
	d <- merge(d, g, by = "trial_id", all.x = TRUE)
	d <- unique(d)

	d$N_fertilizer <- NA_real_
	d$P_fertilizer <- NA_real_
	d$K_fertilizer <- NA_real_
	none <- !is.na(d$fertilizer_type) & d$fertilizer_type == "none"
	d$N_fertilizer[none] <- 0
	d$P_fertilizer[none] <- 0
	d$K_fertilizer[none] <- 0

	d$yield_part <- "seed"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- !is.na(d$latitude) & !is.na(d$longitude)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
