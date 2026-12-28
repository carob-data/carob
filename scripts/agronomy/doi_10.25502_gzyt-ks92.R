# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa focal adapt trial - Uganda, 2015, season I climbing bean II

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The amount of fertilizer is not given.
	The fertilizer of the N2Africa plot is different in the first questionnaire (s5zv-p584) for some farms, e.g. TSP there and DAP here.
	Some farmers had already consumed or sold a part of the harvest; it is not clear if that is in the weight, so these yields may be too low.
	Some seed rates are too high to be likely (up to 875 kg/ha), so the plot area or the amount of seed may be wrong for these plots.
	FB_ADAP_UG_BEAN_295 has no weight, but the text says that the harvest was 11.45 kg.
"

notes <- "
	Second questionnaire of the climbing bean trial, with the harvest. The first one is s5zv-p584; it has the variety, spacing, staking, soil and household.
	The keys to merge the two are hhid and plot_id.
	The plot areas are not in this dataset. They are read from s5zv-p584, for the same farm and plot. Seven farms are not in it, and have no yield.
	Farms have a plot with the N2Africa package, and some have their own beans or a control plot.
	The weight is of shelled grain (yield_part is seed) or of pods. Plots with both weights have no yield, because it is not clear if these can be added.
	Yield is zero for plots that were completely destroyed by animals or disease (KAB_041, KAN_411, KAB_006), according to the farmer.
	The yield of the N2Africa plot of BEAN_370 (12 t/ha of pods from 5 m2) is impossible and was removed.
	Dates in 1999 are missing dates. Harvest dates are day-month, also if they look like month/day.
	The planting date of BEAN_158 (August) is after the season and was removed.
	Coordinates are of the house, with one decimal.
	NOT PROCESSED
	experiment.csv: scores and opinions of the farmers, severity of pests, diseases and drought, dates of staking and weeding
	production.csv: harvest of other fields in the previous season, mostly in bags or bunches of unknown weight
	production_constraints.csv: reasons for poor harvests
	labour_income_and_assets.csv, nutrition.csv, land_crops_and_livestock.csv: only have farm ids and the number of fields
"

	uri <- "doi:10.25502/gzyt-ks92"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	# first questionnaire, for the plot areas
	ff2 <- carobiner::get_data("doi:10.25502/s5zv-p584", path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "fertilizer_type;OM_used",
		response_vars = "yield",
		related_to = "agronomy:doi_10.25502_s5zv-p584",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-07-29",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "general.csv"]
	f2 <- ff[basename(ff) == "experiment.csv"]
	f3 <- ff2[basename(ff2) == "experiment.csv"]

	# location
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# inputs, dates and weights by plot
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# plot areas
	r3 <- read.csv(f3, na.strings = c("", "NA"))

	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Uganda",
		adm1 = ifelse(grepl("_KAB_", r1$farm_id), "Kabale", ifelse(grepl("_KAN_", r1$farm_id), "Kanungu", "Kapchorwa")),
		location = carobiner::fix_name(gsub(" *, *", ", ", r1$lga_district_woreda), "title"),
		latitude = r1$gps_latitude_hh.decimal_degrees,
		longitude = r1$gps_longitude_hh.decimal_degrees,
		elevation = r1$gps_altitude_hh.m,
		geo_from_source = TRUE,
		geo_uncertainty = 8000
	)

	# one record per plot
	plots <- data.frame(plot_id = c("N2Africa", "own", "control"), name = c("n2africa_plot", "own_legume_plot", "control_plot"),
		inputs = c("inputs_n2a_plot", "inputs_own_legume_plot", "inputs_control_plot"), treatment = c("N2Africa package", "farmer practice", "control"))
	d <- lapply(1:3, \(i) {
		data.frame(
			hhid = r2$farm_id,
			plot_id = plots$plot_id[i],
			treatment = plots$treatment[i],
			planted = grepl(gsub("control_plot", "contr", plots$name[i]), r2$indicate_all_legume_plots_the_farmer_planted),
			planting_date = r2[[paste0("date_of_planting_", i)]],
			harvest_date = r2[[paste0("date_of_final_harvest_", i)]],
			inputs = r2[[plots$inputs[i]]],
			fertilizer_type = r2[[paste0("type_of_fertilizer_used_", plots$name[i])]],
			practices = r2[[paste0("practices_", plots$name[i])]],
			seed = r2[[paste0("amount_of_seed_planted_crop_1_plot_", i)]],
			grain = r2[[paste0("grain_weight_kg_shelled_grain_crop_1_plot_", i, ".kg")]],
			pods = r2[[paste0("pod_weight_kg_unshelled_grain_groundnut_crop_1_plot_", i, ".kg")]]
		)
	})
	d <- do.call(rbind, d)
	d <- d[d$planted, ]

	# plot areas (m2), with the farm ids written as in this dataset
	r3 <- r3[!duplicated(r3$farm_id), ]
	hhid <- gsub("(KAB|KAN)([0-9])", "\\1_\\2", gsub("UG_UG", "UG_", r3$farm_id))
	n2 <- data.frame(hhid = hhid, plot_id = "N2Africa", plot_area = r3$area_of_n2africa_plot.m2)
	# 14.56 in the data, but the width and length are 4.7 and 14.8 m
	n2$plot_area[n2$hhid == "FB_ADAP_UG_KAN_343"] <- 69.56
	own <- data.frame(hhid = hhid, plot_id = "own", plot_area = r3$area_of_own_legume_plot)
	# one value above 10 is in m2
	i <- which(r3$unit_of_own_legume_plot_area == "acre" & own$plot_area < 10)
	own$plot_area[i] <- own$plot_area[i] * 4047
	control <- data.frame(hhid = hhid, plot_id = "control", plot_area = r3$area_of_control_plot.m)

	d <- merge(d, rbind(n2, own, control), by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)

	both <- !is.na(d$grain) & !is.na(d$pods)
	d$yield <- ifelse(is.na(d$grain), d$pods, d$grain) * 10000 / d$plot_area
	d$yield[both] <- NA
	d$yield_part <- ifelse(is.na(d$grain), "pod", "seed")
	i <- (d$hhid %in% c("FB_ADAP_UG_KAB_041", "FB_ADAP_UG_KAB_006") & d$plot_id == "N2Africa") | d$hhid == "FB_ADAP_UG_KAN_411"
	d$yield[i] <- 0
	d$yield_part[i] <- "seed"
	d$yield[d$hhid == "FB_ADAP_UG_BEAN_370" & d$plot_id == "N2Africa"] <- NA
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$seed_rate <- d$seed * 10000 / d$plot_area

	x <- as.Date(d$planting_date, "%m/%d/%Y")
	d$planting_date <- ifelse(format(x, "%Y") %in% "2015" & x < as.Date("2015-06-01"), as.character(x), "2015")
	x <- as.Date(gsub("/", "-", d$harvest_date), "%d-%m-%Y")
	d$harvest_date <- ifelse(format(x, "%Y") %in% "2015", as.character(x), NA)

	d$fertilizer_used <- grepl("mineral", d$inputs)
	d$fertilizer_type <- ifelse(d$fertilizer_used, gsub("Urea", "urea", d$fertilizer_type), "none")
	d$OM_used <- grepl("organic", d$inputs)
	d$OM_type <- ifelse(d$OM_used, "unknown", "none")
	d$inoculated <- grepl("inoculant", d$inputs)
	d$insecticide_used <- grepl("insecticide", d$inputs)
	d$weeding_times <- lengths(regmatches(d$practices, gregexpr("weeding", d$practices)))
	# the amounts of DAP, TSP, urea and NPK are not known
	d$N_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "TSP"), 0, NA)
	d$P_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "urea"), 0, NA)
	d$K_fertilizer <- ifelse(d$fertilizer_type %in% "NPK", NA, 0)
	d[c("planted", "inputs", "practices", "seed", "grain", "pods")] <- NULL

	d$crop <- "common bean"
	d$variety_type <- "climbing"
	d$season <- "first"
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
