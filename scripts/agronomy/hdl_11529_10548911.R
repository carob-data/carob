# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cropping_system: cropping system named on the data sheet
# maize_equivalent_yield: maize-equivalent yield (kg/ha) by season (kharif, rabi, annual) in long table
# input_water_tot: total water input, rainfall plus irrigation (mm), by season in long table
# gross_return: gross return (USD/ha) by season in long table
# net_return: net return (USD/ha) by season in long table
# bc_ratio: benefit-cost ratio by season in long table
# protein_yield: total protein harvested (kg/ha) by season in long table

carob_script <- function(path) {

"
Sustainability, productivity, profitability and nutritional diversity of six cropping systems under conservation agriculture: a long term study in eastern India.

Intensive rice-wheat under conventional tillage is the main system of the Eastern Gangetic Plains. This workbook reports kharif, rabi, and whole-system maize-equivalent yield, rainfall, labour, costs, returns, water, and protein for six cropping systems and three tillage methods.
"

	notes <- "
	Long-term conservation-agriculture cropping-system trial at BAU Sabour, Bhagalpur, Bihar, India (Dutta et al. 2023, Agricultural Systems).
	Site, coordinates, 37 m elevation, RCBD, 48 m2 plots, clay loam soil, crop-specific N/P/K fertilizer rates, and crop yield moisture contents come from the bundled PDF; ZT mapped to none, PB to permanent beds, CT to conventional.
	Workbook reports maize-equivalent yield (t/ha -> kg/ha) for kharif, rabi, and whole-system (annual) rather than single-crop grain yields, so single-crop yield and yield_part are omitted.
	Cost, gross return, and net return headers say Rs/ha, but Table 5 of the bundled paper confirms values are in USD/ha (1 USD = 74 INR).
	Rainfall, labour, cost, and irrigation-water productivity map to standard terminag variables rain (mm), labour (person-days/ha), variable_cost (USD/ha), and WP_total (kg/m3) in the long table.
	MISSING: single-crop grain yield, yield_part, harvest_date (not in workbook).
	NOT PROCESSED: year index column (Year1 stored in trial_id and planting_date), empty Sheet3, bundled paper PDF.
	"

	uri <- "hdl:11529/10548911"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; BAUB; CSIRO",
		publication = "doi:10.1016/j.agsy.2023.103641",
		project = "SRFSI",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "land_prep_method;cropping_system",
		response_vars = "maize_equivalent_yield",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-12-15",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 7
	)

	f <- ff[basename(ff) == "Cropping systems_CA data_Dutta.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	nm <- names(r)
	col <- function(pat) {
		i <- grep(pat, nm)
		if (length(i) != 1) stop(paste("column", pat))
		r[[i]]
	}
	num <- function(z) {
		if (is.numeric(z)) return(z)
		z <- trimws(as.character(z))
		z[z %in% c("", "NA", "n/a")] <- NA_character_
		z[!is.na(z) & grepl("[[:alpha:]]", z)] <- NA_character_
		as.numeric(z)
	}

	# code lookups: tillage, and the crop of each season in each system
	lp <- c(ZT="none", PB="permanent beds", CT="conventional")
	kh <- c(RW="rice", MW="maize", MM="maize", MMus="maize", MC="maize", SM="soybean")
	ra <- c(RW="wheat", MW="wheat", MM="maize", MMus="mustard", MC="chickpea", SM="maize")

	# fertilizer (kg/ha) as N:P:K, by system code, from the paper
	f_kh <- c(RW="120:60:40", MW="120:60:40", MM="120:60:40", MMus="120:60:40", MC="120:60:40", SM="20:80:40")
	f_ra <- c(RW="120:60:40", MW="120:60:40", MM="150:90:60", MMus="80:40:40", MC="20:50:0", SM="150:90:60")
	npk <- function(x, i) as.numeric(sapply(strsplit(x, ":"), "[", i))

	# moisture content (%) to which yields were adjusted, by crop, from the paper
	moist <- c(maize=14, rice=14, wheat=12, chickpea=12, soybean=10, mustard=10)

	lp_code <- trimws(as.character(col("^Tillage$")))
	cs_code <- trimws(as.character(col("^CS$")))
	sys <- tolower(trimws(as.character(col("^Cropping System$"))))

	# dropping blank rows first, then validating what is left
	keep <- !is.na(lp_code) & !is.na(cs_code)
	r <- r[keep, , drop = FALSE]
	lp_code <- lp_code[keep]
	cs_code <- cs_code[keep]
	sys <- sys[keep]

	land <- unname(lp[lp_code])
	kh_crop <- unname(kh[cs_code])
	ra_crop <- unname(ra[cs_code])
	fk <- unname(f_kh[cs_code])
	fr <- unname(f_ra[cs_code])
	N_kh <- npk(fk, 1); P_kh <- npk(fk, 2); K_kh <- npk(fk, 3)
	N_ra <- npk(fr, 1); P_ra <- npk(fr, 2); K_ra <- npk(fr, 3)
	if (any(is.na(land)) || any(is.na(kh_crop))) stop("unknown tillage or system code")

	season1 <- trimws(as.character(col("^Year1$")))

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		country = "India",
		adm1 = "Bihar",
		adm2 = "Bhagalpur",
		location = "Sabour",
		site = "Bihar Agricultural University",
		latitude = 25.2611,
		longitude = 87.0450,
		elevation = 37,
		trial_id = season1,
		planting_date = substr(season1, 1, 4),
		rep = as.integer(num(col("^Replication$"))),
		plot_area = 48,
		soil_texture = "clay loam",
		land_prep_method = land,
		cropping_system = sys,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = TRUE
	)

	mk_season <- function(lbl, key, crop_, N, P, K, moist) {
		data.frame(
			record_id = d$record_id,
			season = lbl,
			crop = crop_,
			N_fertilizer = N,
			P_fertilizer = P,
			K_fertilizer = K,
			yield_moisture = moist,
			maize_equivalent_yield = num(col(paste0("^", key, " Maize Equivalent"))) * 1000,
			rain = num(col(paste0("^Rainfall received ", key, "$"))),
			labour = num(col(paste0("^", key, " labour"))),
			variable_cost = num(col(paste0("^", key, " Cost"))),
			currency = "USD", # as noted in table 5 in the publication
			gross_return = num(col(paste0("^", key, " Gross"))),
			net_return = num(col(paste0("^", key, " Net"))),
			bc_ratio = num(col(paste0("^", key, " B:C"))), # benefit:cost ratio
			input_water_tot = num(col(paste0("^Input water .* ", key, "$"))), # total water input (rainfall + irrigation)
			WP_total = num(col(paste0("^Iwp .* ", key, "$"))),
			protein_yield = num(col(paste0("^", key, " Protein"))) * 1000 # total quantity of protein harvested
		)
	}
	dlong <- rbind(
		mk_season("kharif", "Kharif", kh_crop, N_kh, P_kh, K_kh, unname(moist[kh_crop])),
		mk_season("rabi", "Rabi", ra_crop, N_ra, P_ra, K_ra, unname(moist[ra_crop])),
		mk_season("system", "System", as.character(NA), N_kh + N_ra, P_kh + P_ra, K_kh + K_ra, NA)
	)
	val_cols <- setdiff(names(dlong), c("record_id", "season", "crop", "N_fertilizer", "P_fertilizer", "K_fertilizer", "yield_moisture"))
	dlong <- dlong[rowSums(!is.na(dlong[, val_cols])) > 0, ]
	dlong$season[dlong$season == "system"] <- "annual" # since there are only 2 seasons for the trial, replace system with "annual"

	carobiner::write_files(path, meta, d, long = dlong, notes = notes)
}
