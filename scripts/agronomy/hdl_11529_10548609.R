# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"We investigated the effect of bed width on grain yield under irrigated and rainfed conditions, for crops grown on permanent beds, where the top of the raised beds is not tilled. The study included nine sites in Central Mexico, where wide and narrow permanent beds were compared at the same site for at least three consecutive crop cycles. Six trials were selected under rainfed conditions in the states of Queretaro, Guanajuato, Michoacan, and State of Mexico, and three more with irrigation, which were located in Guanajuato and Queretaro. The data were collected in different periods, from 2007 to 2019. The database contains yield data for maize (Zea mays L.), wheat (Trititcum aestivum L.) and barley (Hordeum vulgare L.) planted on wide and narrow permanent beds."

issues <- "
	The yield of the narrow beds in San Juan del Rio I (2014, replicate 1) is that of the wide beds in hdl:11529/10549071.
"

notes <- "
	Per the Overview sheet, narrow permanent beds (0.75-0.80 m) are mapped to land_prep_method = permanent beds and wide permanent beds (1.50-1.60 m) to wide permanent beds, with bed type also preserved in treatment.
	Per the Overview sheet, Yield_moist is at 14% moisture for maize and 12% moisture for small grains (wheat, barley).
	Penjamo_GTO 2017 irrigated maize rep 1 contains 6 wide-bed sub-plots, two of which share identical yield (11.531974 t/ha) without a plot_id column; all raw rows are kept.
	duplicate_in: 18 records with wide beds in Cadereyta and San Juan del Rio I are also in hdl:11529/10549071.
	duplicate_of: the 20 records of San Juan del Rio III are also in hdl:11529/10548972, that has more treatments.
"

	uri <- "hdl:11529/10548609"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT;UCD",
		publication = NA,
		related_to = "overlaps:hdl_11529_10549071;overlaps:hdl_11529_10548972",
		project = NA,
		data_type = "experiment",
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2024-03-14",
		response_vars = "yield",
		treatment_vars = "land_prep_method;irrigated"
	)

	f <- ff[basename(ff) == "DAT-BedWidth-2021-07.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data")

	d <- data.frame(
		crop = tolower(r$Crop),
		country = "Mexico",
		adm1 = r$State,
		adm2 = r$Municipality,
		location = r$Site_experiment,
		planting_date = as.character(r$Year),
		yield_part = "grain",
		yield = r$Yield_moist * 1000,
		yield_moisture = ifelse(tolower(r$Crop) == "maize", 14, 12),
		yield_isfresh = FALSE,
		rep = as.integer(r$Num_Rep),
		irrigated = r$Water_Regime == "Irrigated",
		treatment = paste(tolower(r$Beds), "permanent beds"),
		land_prep_method = ifelse(r$Beds == "Wide", "wide permanent beds", "permanent beds"),
		on_farm = FALSE,
		is_survey = FALSE
	)

	gg <- data.frame(
		adm2 = c("Cadereyta", "Indaparapeo", "San Juan del Rio I",
			"Apaseo el Alto", "Irapuato", "San Juan del Rio III",
			"Texcoco", "Penjamo"),
		longitude = c(-99.666, -100.9429, -99.9879, -100.5922, -101.3885,
			-99.9643, -98.8554, -101.8405),
		latitude = c(20.7912, 19.7602, 20.3756, 20.4326, 20.6749,
			20.428, 19.4756, 20.4055),
		geo_from_source = FALSE
	)

	d <- merge(d, gg, by = "adm2", all.x = TRUE, sort = FALSE)
	d$trial_id <- paste(d$location, d$planting_date, sep = "_")

	# the wide beds at two stations; found by location, year, replicate and yield
	year <- as.integer(substr(d$planting_date, 1, 4))
	wide <- (d$treatment %in% "wide permanent beds") &
		(((d$adm2 %in% "Cadereyta") & (year >= 2016)) | ((d$adm2 %in% "San Juan del Rio I") & (year >= 2014)))
	d$duplicate_in <- ifelse(wide, "hdl_11529_10549071", NA)
	# the trial in San Juan del Rio III is also in 10548972; found by season, treatment, replicate and yield
	d$duplicate_of <- ifelse(d$adm2 %in% "San Juan del Rio III", "hdl_11529_10548972", NA)

	carobiner::write_files(path, meta, d, notes=notes, issues=issues)
}

