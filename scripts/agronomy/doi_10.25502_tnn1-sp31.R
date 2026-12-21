# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa diagnostic trial - Eastern Uganda, 2014, Season II

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	Some plots have contradictions between description_treatment and recorded TSP/gypsum weights (e.g. weights entered on plots described as no fertilizer, or NA on fertilized plots); weights are used when present and NAs on plots described as fertilized remain NA.
"

notes <- "
	Yield is derived from unshelled groundnut pod weight (kg/plot) converted to kg/ha; plots 5-8 are present on only 4 farms.
	Variety is extracted per plot from description_treatment (Serenut 5 vs Serenut 6); row_spacing is computed as plot_width / number_of_rows * 100 (cm).
	Missing or erroneous household GPS coordinates (farm 8 lon 33.0, farm 9 NA) were filled from field GPS coordinates; source GPS coordinates are rounded to 0.1 degree.
	Farm 11 harvest date 2015-12-22 was corrected to 2014-12-22 (1-year typo in 2014 Season II trial); partial YYYY-MM harvest dates are preserved; planting_date set to 2014 from trial title.
	yield_moisture, irrigation status, and exact planting dates are not reported.
	NOT PROCESSED: relative_performance_plot_* (qualitative farmer comparison), germination ratings, and household files (nutrition.csv, production.csv, labour_income_and_assets.csv, land_crops_and_livestock.csv).
"

	uri <- "doi:10.25502/tnn1-sp31"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;P_fertilizer;S_fertilizer",
		response_vars = "yield;fwy_storage;fwy_total",
		carob_contributor = "Kudzaishe M. Muzata",
		carob_date = "2026-07-13",
		carob_completion = 40,
		carob_effort = 18
	)

	f1 <- ff[basename(ff) == "experiment.csv"]
	f2 <- ff[basename(ff) == "general.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	# extract data for each experimental plot (1-8)
	make_plot <- function(i) {
		width_col <- grep(paste0("width_of_harvested_plot_crop_1_plot_", i), names(r1), value = TRUE)
		pod_col <- grep(paste0("pod_weight.*crop_1.*plot_", i, "\\.kg$"), names(r1), value = TRUE)
		trt <- trimws(as.character(r1[[paste0("description_treatment_", i)]]))
		trt[trt == ""] <- NA_character_
		var_from_trt <- ifelse(grepl("SERENUT\\s*6", trt, ignore.case = TRUE), "Serenut 6",
			ifelse(grepl("SERENUT\\s*5", trt, ignore.case = TRUE), "Serenut 5", NA_character_))
		var_fallback <- trimws(as.character(r1[["experimental_treatments_variety_crop_1"]]))
		var_fallback[tolower(var_fallback) %in% c("", "groundnut")] <- NA_character_
		variety <- ifelse(!is.na(var_from_trt), var_from_trt, carobiner::fix_name(var_fallback, "title"))

		plot_width <- as.numeric(r1[[width_col[1]]])
		plot_length <- as.numeric(r1[[paste0("depth_of_harvested_plot_perpen_dicular_to_rows_crop_1_plot_", i, ".m")]])
		plot_area <- plot_width * plot_length
		num_rows <- as.numeric(r1[[paste0("number_of_rows_in_plot_crop_1_plot_", i)]])
		tsp <- as.numeric(r1[[paste0("fert_1_kg_plot_plot_", i, ".kg_per_plot")]])
		gyp <- as.numeric(r1[[paste0("fert_2_kg_plot_plot_", i, ".kg_per_plot")]])

		# TSP = 46% P2O5 (P = P2O5 / 2.29); gypsum = 18.5% S
		p_fert <- (tsp / plot_area) * 0.46 / 2.29 * 10000
		s_fert <- (gyp / plot_area) * 0.185 * 10000
		no_fert <- !is.na(trt) & grepl("no fertilizer", trt, ignore.case = TRUE)
		has_tsp <- !is.na(trt) & grepl("TSP", trt, ignore.case = TRUE)
		has_gyp <- !is.na(trt) & grepl("GYPSUM", trt, ignore.case = TRUE)
		p_fert[is.na(p_fert) & (no_fert | (has_gyp & !has_tsp))] <- 0
		s_fert[is.na(s_fert) & (no_fert | (has_tsp & !has_gyp))] <- 0

		pod_weight <- as.numeric(r1[[pod_col[1]]])
		biomass_kg <- as.numeric(r1[[paste0("above_ground_biomass_weight_husks_stover_res_crop_1_plot_", i, ".kg")]])
		yld <- (pod_weight / plot_area) * 10000

		d <- data.frame(
			hhid = as.character(r1[["id"]]),
			trial_id = r1[["farm_id"]],
			treatment = trt,
			plot_id = as.character(i),
			variety = variety,
			plot_width = plot_width,
			plot_length = plot_length,
			plot_area = plot_area,
			row_spacing = (plot_width / num_rows) * 100, # m -> cm
			N_fertilizer = 0,
			P_fertilizer = p_fert,
			K_fertilizer = 0,
			S_fertilizer = s_fert,
			lime = 0,
			inoculated = tolower(trimws(as.character(r1[[paste0("inoculant_y_n_plot_", i)]]))) == "y",
			yield = yld,
			fwy_storage = yld,
			fwy_total = (biomass_kg / plot_area) * 10000
		)
		d[!is.na(d$yield), ]
	}

	d1 <- do.call(rbind, lapply(1:8, make_plot))

	# normalise treatment text
	d1$treatment <- gsub("ground nut variety | applied", "", trimws(d1$treatment))
	d1$treatment <- gsub(" with | plus ", ", ", d1$treatment)
	d1$treatment <- gsub("fertilizers", "fertilizer", d1$treatment)
	d1$treatment <- gsub(", fertilizer", ",", d1$treatment)
	d1$treatment[d1$treatment == ""] <- NA_character_

	# build ISO harvest dates preserving YYYY-MM when day is missing
	h_yr <- as.integer(r2[["date_harvest_yyyy_technician_1"]])
	h_mo <- match(tolower(trimws(as.character(r2[["date_harvest_mm_technician_1"]]))), tolower(month.name))
	h_dy <- as.integer(r2[["date_harvest_dd_technician_1"]])
	# farm 11 recorded 22 December 2015 in this 2014 Season II trial (1-year typo)
	h_yr[r2[["id"]] == 11 & !is.na(h_yr) & h_yr == 2015 & !is.na(h_mo) & h_mo == 12] <- 2014L
	hdate <- ifelse(!is.na(h_yr) & !is.na(h_mo) & !is.na(h_dy), sprintf("%04d-%02d-%02d", h_yr, h_mo, h_dy),
		ifelse(!is.na(h_yr) & !is.na(h_mo), sprintf("%04d-%02d", h_yr, h_mo), NA_character_))

	# use household GPS, falling back to field GPS when missing or out of district (farm 8 lon 33.0)
	lat <- as.numeric(r2[["gps_latitude_hh.decimal_degrees"]])
	lon <- as.numeric(r2[["gps_longitude_hh.decimal_degrees"]])
	lat_f <- as.numeric(r2[["gps_latitude_field"]])
	lon_f <- as.numeric(r2[["gps_longitude_field"]])
	bad_geo <- is.na(lat) | is.na(lon) | lon < 33.5
	lat[bad_geo] <- lat_f[bad_geo]
	lon[bad_geo] <- lon_f[bad_geo]

	adm3 <- carobiner::fix_name(trimws(r2[["sector_ward"]]), "title")
	adm3[adm3 == "Goligoli"] <- "Goli Goli"

	d2 <- data.frame(
		hhid = as.character(r2[["id"]]),
		trial_id = r2[["farm_id"]],
		country = "Uganda",
		adm2 = carobiner::fix_name(trimws(r2[["district"]]), "title"),
		adm3 = adm3,
		location = carobiner::fix_name(trimws(r2[["village"]]), "title"),
		latitude = lat,
		longitude = lon,
		geo_from_source = TRUE,
		elevation = as.numeric(r2[["gps_altitude_hh.m"]]),
		harvest_date = hdate
	)

	d <- merge(d1, d2, by = c("hhid", "trial_id"), all.x = TRUE)
	d$trial_id <- as.character(as.integer(as.factor(d$trial_id)))

	has_p <- !is.na(d$P_fertilizer) & d$P_fertilizer > 0
	has_s <- !is.na(d$S_fertilizer) & d$S_fertilizer > 0
	no_ps <- !is.na(d$P_fertilizer) & d$P_fertilizer == 0 & !is.na(d$S_fertilizer) & d$S_fertilizer == 0
	d$fertilizer_type <- ifelse(has_p & has_s, "TSP;gypsum",
		ifelse(has_p, "TSP",
		ifelse(has_s, "gypsum",
		ifelse(no_ps, "none", NA_character_))))

	d$yield_part <- "pod" # recorded as unshelled pods, no values for shelled grain given
	d$yield_isfresh <- NA # not stated
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$crop <- "groundnut"
	d$planting_date <- "2014"
	d$season <- "second"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

