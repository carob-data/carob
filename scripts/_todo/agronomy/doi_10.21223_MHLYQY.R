# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_generation: number of generations that the vines were multiplied after the clean planting material

carob_script <- function(path) {

"
Dataset for: Eliciting farmers’ demand for quality and nutritionally enhanced sweetpotato planting material in Rwanda

Sweetpotato (Ipomoea batatas L.) is an important staple and food security crop in Rwanda. It is widely consumed by many households, mostly in boiled form . Per capita sweetpotato production in Rwanda is among the highest in SSA. Sweetpotato, especially the biofortified orange-fleshed varieties with proven efficacy , can play a greater role on the immediate and long-term food and nutrition security in Rwanda. However, improving the productivity of sweetpotato is hindered by several factors, most importantly, the access to quality planting material. The existing material, mainly sourced informally from farmers, is recycled, hence oftentimes heavily infected with yield-degenerating virus diseases and pests (especially weevils). To date, however, projects and NGOs are the major buyers of quality vines from Descentralized Vine Multipliers while the majority of farmers obtain their sweetpotato planting material from own sources or neighboring farmers. This leads to the following research questions: what premium price are farmers willing to pay for quality vines and what are the drivers of the demand for quality vines? Are farmers willing to pay a premium for the high beta carotene nutritious biofortified varieties? The database present the data of the a willingness to pay (WTP) approach using auctions. Based on this design, each participant had a total of 11 bids (3 bids in Round 1 and 2 bids in the subsequent 4 rounds). In addition to estimating the average WTP for quality seed and a biofortified sweetpotato (i.e., OFSP) variety, econometric models will be estimated to examine the factors that affect WTP for quality seed and the biofortified sweetpotato variety.
"

issues <- "
	The plot size is not given. The area is computed as plants counted x spacing (0.3 x 0.8 m), so missing plants would make the yield too high.
	Quality seed and farmer seed have the same number of generations at three sites (8, 23 and 24).
	The dictionary says that inorganic fertilizer was used in the previous season, the questionnaire says before planting (sites 24 and 25).
"

notes <- "
	Only the 29 demonstration sites are used: each has two plots with variety Kabode, one with quality seed from a vine multiplier and one with seed from neighbors.
	The sites were harvested in front of the farmers in the last round of the auctions. harvest_date is the most common date of that round at the site.
	The marketable weights of 1054 (plot 1 of site 4) and 1040 kg (plot 2 of site 14) lack the decimal point and are 10.54 and 10.40 kg.
	The 751 non-marketable roots of plot 2 of site 15 (3.85 kg) is an error; storage_density is NA.
	At site 6 both plots have the code of quality seed; the second plot, with vines of the fourth generation, is taken as farmer seed.
	Coordinates are in the data as degrees, minutes and seconds without separators; the names longitude and latitude are switched.
	Code 9 for the soil type and pest control is not defined, and NA.
	The planting date is not in the data. Manure amounts (100 to 250) have no usable unit.
	NOT PROCESSED
	biding_sheet_1 to 4: what 696 farmers would pay for a bundle of vines in an auction (demo_id is the site).
	Names and phone numbers of the farmers; the age and the type of the farmer.
"

	uri <- "doi:10.21223/MHLYQY"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = "doi:10.4160/02568748CIPWP20213",
		project = NA,
		design = "two plots per site, the sites are the replicates",
		data_type = "on-farm experiment",
		treatment_vars = "seed_source",
		response_vars = "yield;yield_marketable;storage_density;tuber_density_marketable",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "monitoring.xls"]
	f2 <- ff[basename(ff) == "biding_sheet_4.xls"]

	# demonstration sites
	r1 <- carobiner::read.excel(f1, sheet="Data")
	# last round of the auctions, for the harvest date
	r2 <- carobiner::read.excel(f2, sheet="Data")

	# the variables end with _1 and _2 for the two plots of a site
	d1 <- lapply(1:2, \(i) {
		x <- r1[paste0("m09_", c("14a", "14b", "15b", "16", "17", "19", "21", "22", "23", "24", "25", "26", "29", "33", "34", "35b"), "_", i)]
		names(x) <- c("position", "previous", "fert_before", "pest", "weeding", "plants", "soil", "generation", "n_market", "n_other", "kg_market", "kg_other", "irrigation", "manure", "fertilizer", "product")
		data.frame(site_id = r1$farmer_id, plot = i, x)
	})
	d1 <- do.call(rbind, d1)

	# lost decimal points
	d1$kg_market <- ifelse(d1$kg_market > 1000, d1$kg_market / 100, d1$kg_market)
	d1$n_other[d1$n_other > 500] <- NA
	# m2, from the number of plants and the spacing
	area <- d1$plants * 0.3 * 0.8

	d <- data.frame(
		trial_id = as.character(d1$site_id),
		plot_id = paste(d1$site_id, d1$plot, sep="-"),
		treatment = c("quality seed", "farmer seed")[d1$plot],
		seed_source = c("vine multiplier", "neighbor")[d1$plot],
		seed_generation = as.integer(d1$generation),
		plot_area = area,
		yield = 10000 * (d1$kg_market + d1$kg_other) / area,
		yield_marketable = 10000 * d1$kg_market / area,
		storage_density = 10000 * (d1$n_market + d1$n_other) / area,
		tuber_density_marketable = 10000 * d1$n_market / area,
		landscape_position = c("upper slope", "middle slope", "lower slope")[d1$position],
		previous_crop = ifelse(d1$previous == 1, "sweetpotato", NA),
		pesticide_used = c("0"=FALSE, "1"=TRUE)[as.character(d1$pest)],
		weeding_times = as.integer(d1$weeding),
		soil_texture = c("3"="sandy loam", "4"="clay loam", "5"="clay")[as.character(d1$soil)],
		irrigated = d1$irrigation > 0,
		irrigation_method = c("none", "manual", "drip")[d1$irrigation + 1],
		OM_used = d1$manure == 1,
		# where "inorganic fertilizer" was used, the product is manure (sites 1, 2, 4, 5 and 6)
		fertilizer_used = ifelse(d1$fertilizer == 1 & !grepl("MA[NR]URE", d1$product), TRUE, FALSE)
	)
	# not clear if fertilizer was applied before planting
	d$fertilizer_used[d1$fert_before == 1] <- NA
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	# dates are numbers: ddmmyyyy, without the first zero
	day <- sprintf("%08d", as.integer(r2$date))
	day <- paste(substr(day, 5, 8), substr(day, 3, 4), substr(day, 1, 2), sep="-")
	day <- tapply(day, r2$demo_id, \(i) names(which.max(table(i))))
	dd <- data.frame(trial_id = names(day), harvest_date = as.vector(day))

	# 13325 is 1 degree, 33 minutes, 25 seconds; south
	lat <- sprintf("%06d", as.integer(r1$m09_09))
	lon <- sprintf("%06d", as.integer(r1$m09_10))
	ds <- data.frame(
		trial_id = as.character(r1$farmer_id),
		country = "Rwanda",
		adm2 = carobiner::fix_name(r1$district_name, "title"),
		adm3 = carobiner::fix_name(r1$sector_name, "title"),
		adm4 = carobiner::fix_name(r1$cell_name, "title"),
		location = carobiner::fix_name(r1$vill_name, "title"),
		latitude = -1 * carobiner::dms_to_dd(as.numeric(substr(lat, 1, 2)), as.numeric(substr(lat, 3, 4)), as.numeric(substr(lat, 5, 6)), hem="N"),
		longitude = carobiner::dms_to_dd(as.numeric(substr(lon, 1, 2)), as.numeric(substr(lon, 3, 4)), as.numeric(substr(lon, 5, 6)), hem="E"),
		elevation = r1$m09_11a,
		farmer_gender = c("female", "male")[r1$m09_08c + 1]
	)
	# the GPS error (m) is 4, and 43 at one site; seconds are about 30 m
	ds$geo_uncertainty <- 50
	ds$geo_source <- "GPS"
	ds$geo_from_source <- TRUE
	ds$adm4 <- carobiner::replace_values(ds$adm4, "Mburaburueo", "Mburabuturo")

	d <- merge(d, ds, by="trial_id")
	d <- merge(d, dd, by="trial_id", all.x=TRUE)

	d$crop <- "sweetpotato"
	d$variety <- "Kabode"
	d$variety_type <- "OFSP"
	d$flesh_color <- "orange"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$OM_type <- ifelse(d$OM_used, "farmyard manure", "none")
	d$plant_spacing <- 30
	d$row_spacing <- 80
	d$plant_density <- 10000 / (0.3 * 0.8)
	d$land_prep_method <- "ridge tillage"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
