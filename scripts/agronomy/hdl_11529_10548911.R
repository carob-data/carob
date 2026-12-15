# R script for "carob"
# license: GPL (>=3)

## NOTES
# Long-term conservation-agriculture experiment (Dutta et al. 2023, Agricultural Systems, doi:10.1016/j.agsy.2023.103641). Site details from the bundled PDF: Bihar Agricultural University (BAU), Sabour, Bhagalpur, Bihar, India (25.2611 N, 87.0450 E, 37 m), RCBD, 48 m2 plots, clay loam soil, SRFSI project.
# Info-sheet codes: ZT zero tillage, PB permanent beds, CT conventional tillage. CT also mentions puddling in rice. The row is a whole cropping system, so land preparation is stored as conventional and puddling is not added as a second method.
# The Info sheet spells Miaze and Permanenet. The data sheet spells Maize-chickpea and the tillage code is PB.
# Yield columns are maize-equivalent yield in t/ha, not the grain yield of one component crop. They are stored in kg/ha under new names.
# Cost, gross return, and net return headers in the workbook say Rs/ha, but the bundled paper (p. 6, Table 5) confirms the values are in USD/ha (at 1 USD = 74 INR), so they are stored under *_usd_ha_.
# Sheet3 is empty.

## ISSUES
# Maize-equivalent yield is not the grain yield of one crop, so crop and yield are not filled.
# The season label is not a controlled season name.

## NEW VARIABLES
# cropping_system_: cropping system named on the data sheet.
# season_label_: cropping year label such as 2013-14.
# maize_equivalent_yield_: maize-equivalent yield (kg/ha; t/ha times 1000), by timing (kharif, rabi, system) in long table.
# rainfall_: rainfall received (mm), by timing in long table.
# input_water_: rainfall plus irrigation (mm), by timing in long table.
# labour_days_: labour (mandays/ha), by timing in long table.
# cost_: cost of production (USD/ha; labeled Rs/ha in sheet header, confirmed USD/ha in Table 5 of Dutta et al. 2023), by timing in long table.
# gross_return_: gross return (USD/ha), by timing in long table.
# net_return_: net return (USD/ha), by timing in long table.
# bc_ratio_: benefit-cost ratio, by timing in long table.
# iwp_: irrigation-water productivity (kg/m3), by timing in long table.
# protein_yield_: protein yield (kg/ha; t/ha times 1000), by timing in long table.

## NOT PROCESSED
# The code column CS, because the cropping-system name is stored.
# The year index column. The season label is stored.
# Sheet3.
# The PDF of the paper.


carob_script <- function(path) {

"
Sustainability, productivity, profitability and nutritional diversity of six cropping systems under conservation agriculture: a long term study in eastern India.

Intensive rice-wheat under conventional tillage is the main system of the Eastern Gangetic Plains. This workbook reports kharif, rabi, and whole-system maize-equivalent yield, rainfall, labour, costs, returns, water, and protein for six cropping systems and three tillage methods.
"

	uri <- "hdl:11529/10548911"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.agsy.2023.103641",
		project = "SRFSI",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "land_prep_method",
		response_vars = "maize_equivalent_yield_",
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
		cropping_system_ = sys,
		season_label_ = season,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = TRUE
	)

	mk_season <- function(lbl, key) {
		data.frame(
			record_id = d$record_id,
			timing = lbl,
			maize_equivalent_yield_ = num(col(paste0("^", key, " Maize Equivalent"))) * 1000,
			rainfall_ = num(col(paste0("^Rainfall received ", key, "$"))),
			labour_days_ = num(col(paste0("^", key, " labour"))),
			cost_ = num(col(paste0("^", key, " Cost"))),
			gross_return_ = num(col(paste0("^", key, " Gross"))),
			net_return_ = num(col(paste0("^", key, " Net"))),
			bc_ratio_ = num(col(paste0("^", key, " B:C"))),
			input_water_ = num(col(paste0("^Input water .* ", key, "$"))),
			iwp_ = num(col(paste0("^Iwp .* ", key, "$"))),
			protein_yield_ = num(col(paste0("^", key, " Protein"))) * 1000
		)
	}
	dlong <- rbind(
		mk_season("kharif", "Kharif"),
		mk_season("rabi", "Rabi"),
		mk_season("system", "System")
	)
	val_cols <- setdiff(names(dlong), c("record_id", "timing"))
	dlong <- dlong[rowSums(!is.na(dlong[, val_cols])) > 0, ]

	carobiner::write_files(path, meta, d, long = dlong)
}
