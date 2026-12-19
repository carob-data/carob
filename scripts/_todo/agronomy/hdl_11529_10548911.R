# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cropping_system: cropping system named on the data sheet
# season_label: cropping year label such as 2013-14
# maize_equivalent_yield: maize-equivalent yield (kg/ha) by timing (kharif, rabi, system) in long table
# input_water: rainfall plus irrigation water input (mm) by timing in long table
# cost: total cost of production (USD/ha; confirmed USD/ha in Table 5 despite Rs/ha header) in long table
# gross_return: gross return (USD/ha) by timing in long table
# net_return: net return (USD/ha) by timing in long table
# bc_ratio: benefit-cost ratio by timing in long table
# iwp: irrigation-water productivity (kg/m3) by timing in long table
# protein_yield: protein yield (kg/ha) by timing in long table

carob_script <- function(path) {

"
Sustainability, productivity, profitability and nutritional diversity of six cropping systems under conservation agriculture: a long term study in eastern India.

Intensive rice-wheat under conventional tillage is the main system of the Eastern Gangetic Plains. This workbook reports kharif, rabi, and whole-system maize-equivalent yield, rainfall, labour, costs, returns, water, and protein for six cropping systems and three tillage methods.
"

	notes <- "
	Long-term conservation-agriculture cropping-system trial at BAU Sabour, Bhagalpur, Bihar, India (Dutta et al. 2023, Agricultural Systems).
	Site, coordinates, 37 m elevation, RCBD, 48 m2 plots, and clay loam soil come from bundled PDF; ZT mapped to none, PB to permanent beds, CT to conventional.
	Workbook reports maize-equivalent yield (t/ha -> kg/ha) for whole systems rather than single-crop grain yields, so crop and yield are omitted.
	Cost, gross return, and net return headers say Rs/ha, but Table 5 of the bundled paper confirms values are in USD/ha (1 USD = 74 INR).
	Rainfall and labour map to standard terminag variables rain (mm) and labour (person-days/ha) in the long table.
	MISSING: single-crop grain yield, N/P/K fertilizer, planting_date, harvest_date (not in workbook).
	NOT PROCESSED: CS code column (full name stored), year index column (season_label stored), empty Sheet3, bundled paper PDF.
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
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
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
	lp_code <- trimws(as.character(col("^Tillage$")))
	lp <- c(ZT="none", PB="permanent beds", CT="conventional")
	land <- unname(lp[lp_code])
	sys <- tolower(trimws(as.character(col("^Cropping System$"))))
	season <- trimws(as.character(col("^Year1$")))

	keep <- !is.na(land) & !is.na(sys)
	r <- r[keep, , drop = FALSE]
	land <- land[keep]
	sys <- sys[keep]
	season <- season[keep]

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
		trial_id = season,
		rep = as.integer(num(col("^Replication$"))),
		plot_area = 48,
		soil_texture = "clay loam",
		land_prep_method = land,
		cropping_system = sys,
		season_label = season,
		currency = "USD",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = TRUE
	)

	mk_season <- function(lbl, key) {
		data.frame(
			record_id = d$record_id,
			timing = lbl,
			maize_equivalent_yield = num(col(paste0("^", key, " Maize Equivalent"))) * 1000,
			rain = num(col(paste0("^Rainfall received ", key, "$"))),
			labour = num(col(paste0("^", key, " labour"))),
			cost = num(col(paste0("^", key, " Cost"))),
			gross_return = num(col(paste0("^", key, " Gross"))),
			net_return = num(col(paste0("^", key, " Net"))),
			bc_ratio = num(col(paste0("^", key, " B:C"))),
			input_water = num(col(paste0("^Input water .* ", key, "$"))),
			iwp = num(col(paste0("^Iwp .* ", key, "$"))),
			protein_yield = num(col(paste0("^", key, " Protein"))) * 1000
		)
	}
	dlong <- rbind(
		mk_season("kharif", "Kharif"),
		mk_season("rabi", "Rabi"),
		mk_season("system", "System")
	)
	val_cols <- setdiff(names(dlong), c("record_id", "timing"))
	dlong <- dlong[rowSums(!is.na(dlong[, val_cols])) > 0, ]

	carobiner::write_files(path, meta, d, long = dlong, notes=notes)
}
