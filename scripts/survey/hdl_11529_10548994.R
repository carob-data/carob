# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area of the farm that was used for this crop (all fields and seasons together); ha (checked: field_size is for one field; cropland_used is for all crops)
# off_farm_income: income of the household from outside the farm; currency/year (as in hdl_11529_10548919)

carob_script <- function(path) {

"
Analysis of Household-Level Survey Data: Farm Characteristics and Resource Allocation in Nepal (2023)

Dataset processed from a household-level survey to describe the main farm characteristics, production, and resource allocation in two municipalities across three regions of the country: Surkhet (Gurbhakot) and Khotang (Tuwachung) districts. Data was collected between March and June 2023.
"

issues <- "
	The yields are computed values for the whole farm (t/ha, all fields and seasons of a crop together), and many are not possible:
	rice up to 78.6 t/ha, potato 78.6, banana 283 and mango 629 t/ha. Most values are a multiple of 0.98 t/ha, which is 50 kg per ropani.
	Set to NA: rice (26), maize and wheat (none) above 10 t/ha; millet above 5 t/ha (3: 5.9 to 12.4); lentil above 4 t/ha (10: 4.7 to 7.9);
	potato above 60 t/ha (1: 78.6); banana above 80 t/ha (9: 94 to 283); mango above 50 t/ha (12: 50 to 629).
	Values that were kept but are doubtful: rice, maize and wheat between 8 and 10 t/ha (9.83 t/ha is 10 units of 50 kg per ropani).
	The yields of banana and mango are for areas as small as 0.01 ha.
	Seed, manure and fertilizer are totals in kg for the farm, for all crops and seasons together. They cannot be expressed per ha of a crop, 
	and were removed (they were in seed_rate, OM_amount and fertilizer_amount; fertilizer_amount went up to 4090). fertilizer_used and OM_used say if any was used on the farm.
	The codebook has 1 for male and 2 for female heads of household, but the data have 0 and 1. As before, 1 is taken as male (69 percent).
	age is of the respondent, sex and education are of the head of the household. It is not known if these are the same person.
	63 records have a yield but no area for that crop (banana 21, mango 15, lentil 14, potato 12, maize 1).
"

notes <- "
	Survey of 820 households in 2023 in Gurbhakot (Surkhet) and Halesi Tuwachung (Khotang). One record for each crop of a household (2358 records for nine crops).
	The file with both districts is used. Its records are the same as in the two files by district, but the coordinates are rounded to four decimals.
	The household variables are repeated for each crop. The income is for one year.
	'millet' is not specified in the codebook (in the hills of Nepal that is mostly finger millet). 'masayng' is ricebean.
	variety_type is the dominant type for the crop on the farm: 0 is traditional, 0.5 modern and 1 hybrid; other values are averages over fields and are given as 'mixed'.
	irrigated is TRUE if any part of the crop was irrigated.
	NOT PROCESSED: the season of the crops (areas by season for some crops), the land by season, fallow, trees, animals, fodder, homestead production,
	labour and the participation of women, mechanization, sources of income, food security and diet, effects of the climate, and the TAPE score.
"

	uri <- "hdl:11529/10548994"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT; IWMI; KUN",
		publication = "hdl:10568/139116",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield", 
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-06-30",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,	
		carob_effort = 8
	)
	
	# this file has the records of the two files by district
	f <- ff[basename(ff) == "BD Nepal Houshold processed survey 2023 CIMMYT.xlsx"]
	r <- carobiner::read.excel(f, sheet="DB", na=c("", "#N/A"))

	edu <- c("no formal education", "can read and write", "primary school", "secondary school", "college")

	h <- data.frame(
		hhid = r$hh_id2,
		trial_id = r$hh_id2,
		country = "Nepal",
		adm1 = ifelse(r$district == "Surkhet", "Karnali", "Koshi"),
		adm2 = r$district,
		adm3 = r$municipality,
		adm4 = as.character(r$ward),
		location = r$tole_ham,
		latitude = r$latitud,
		longitude = r$longitud,
		geo_from_source = TRUE,
		elevation = r$altitude,
		survey_year = 2023L,
		on_farm = TRUE,
		is_survey = TRUE,
		# of the respondent
		age = r$farm_age,
		# of the head of the household
		sex = ifelse(r$HH_gender == 1, "male", "female"),
		education = edu[r$farm_edu + 1],
		hh_size = r$HH_hab,
		# km
		market_distance = r$market_dist,
		n_fields = as.integer(r$plots),
		farmland = r$surface,
		cropland_owned = r$ownland_gen,
		cropland_rentedin = r$rentedinland_gen,
		cropland_rentedout = r$rentedoutland_gen,
		cropland_fallow = r$fallow_gen,
		TLU = r$tlu_all,
		hh_income = r$income,
		off_farm_income = r$income_offfarm,
		currency = "NPR",
		# for the farm, not for a crop
		fertilizer_used = r$chemfert_inp > 0,
		OM_used = r$manure_sys == 1
	)
	h$OM_type <- ifelse(h$OM_used, "animal dung", NA)
	h$location[grepl("^\\?+$", h$location)] <- NA
	h$elevation[h$elevation == 0] <- NA

	# one record for each crop of a household; the names in the file are not regular
	crops <- data.frame(
		crop = c("banana", "lentil", "maize", "mango", "ricebean", "millet", "potato", "rice", "wheat"),
		yield_part = c("fruit", "seed", "grain", "fruit", "seed", "grain", "tubers", "grain", "grain"),
		name = c("banana", "lentil", "maize", "mango", "masayng", "millet", "potato", "rice_as", "wheat"),
		area = c("banana", "lentil", "maize", "mango", "masayang", "millet", "potato", "riceasha", "wheat"),
		# t/ha; higher values are taken as errors
		maxyield = c(80, 4, 10, 50, 5, 5, 60, 10, 10)
	)
	x <- lapply(1:nrow(crops), function(i) {
		v <- crops$name[i]
		a <- r[[paste0("su_", crops$area[i])]]
		y <- r[[paste0("yield_", v)]]
		g <- r[[paste0("gen_", v)]]
		y[y > crops$maxyield[i]] <- NA
		a[a == 0] <- NA
		data.frame(
			h,
			crop = crops$crop[i],
			yield_part = crops$yield_part[i],
			crop_area = a,
			# t/ha to kg/ha
			yield = y * 1000,
			irrigated = r[[paste0("irri_", v)]] > 0,
			percentage_sold = r[[paste0("sell_", v)]],
			variety_type = ifelse(g == 0, "traditional", ifelse(g == 0.5, "modern", ifelse(g == 1, "hybrid", "mixed"))),
			keep = r[[paste0("yield_", v)]] > 0
		)
	})
	d <- do.call(rbind, x)
	d <- d[d$keep, ]
	d$keep <- NULL
	d$yield_isfresh <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
