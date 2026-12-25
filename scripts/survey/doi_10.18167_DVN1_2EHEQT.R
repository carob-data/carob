# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Rainfed rice yield and management data from 2006 to 2010 on farmer's fields under conservation agriculture in the Lake Alaotra region of Madagascar

Data on rainfed rice production and management were collected for cropping seasons 2006–2007, 2007–2008, 2008–2009 and 2009–2010 around five villages of the BV-Lac programme on lowland and hillside farmer's fields under conservation agriculture in the Lake Alaotra region of Madagascar, resulting in 3803 site x management x soil x season combinations."

	issues <- "
	The codebook has area in ares for all seasons, but it is clearly in hectares in 2008-09 and 2009-10.
	The codebook has inputs in kg/ha, but in 2008-09 they increase with area and are clearly kg per field.
	In 2008-09, area is rounded to 0.1 ha, so that the input rates of small fields are not precise.
	In 2009-10, no field has urea or NPK, and only 31 of 1151 have manure. These were probably not recorded.
	The composition of the NPK fertilizer is not given. The common 11-22-16 was assumed; the N content matches.
	The type of manure is not given.
	There are 10 pairs of fields that have the same values for all variables.
	Coordinates are for the village (nearest rain gauge) and not for the fields. The source of some is not known.
	"

	notes <- "
	Inputs of 2008-09 were divided by the area. They are NA for the fields with an area of zero.
	A zero area (152 fields in 2008-09 and 2009-10) is from rounding, so field size is NA.
	For 2009-10, inputs that are zero were set to NA.
	Conservation agriculture is no-tillage with a mulch in the paper, so that land preparation is 'none'.
	CA_years is 4 for four or more years (Y4+).
	The weather data are daily rainfall from the gauge in each village.
	NOT PROCESSED
	Rainfall around sowing, before flowering, and in the rainy season. These can be computed from the daily rainfall.
	"

	uri <- "doi:10.18167/DVN1/2EHEQT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIRAD; BRL; AVSF; SD-Mad",
		publication = "doi:10.1017/S0014479714000155",
		project = "BV-Lac;ABACO;Doctorant du Sud",
		design = "Monitoring of farmer's fields around five villages",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-10-18",
		carob_modified_by = "Siyabusa Mkuhlani",
		carob_last_modified = "2024-07-05",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = NA
	)

	f <- ff[basename(ff) == "2006-2010_database_bvlac_bruelle_v01.20201009.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="database")
	r2 <- carobiner::read.excel(f, sheet="rainfall")

	area <- r1$area
	# from ares to ha
	i <- r1$crop_season %in% c("Y06_07", "Y07_08")
	area[i] <- area[i] / 100
	area[area == 0] <- NA

	# from kg per field to kg/ha
	per_field <- r1$crop_season == "Y08_09"
	to_ha <- function(x) {
		i <- per_field & (x > 0)
		x[i] <- x[i] / area[i]
		x[(r1$crop_season == "Y09_10") & (x == 0)] <- NA
		x
	}
	manure <- to_ha(r1$manure)
	urea <- to_ha(r1$urea)
	npk <- to_ha(r1$npk)

	paste_used <- function(a, b, names) {
		x <- paste0(ifelse(a, names[1], ""), ifelse(a & b, ";", ""), ifelse(b, names[2], ""))
		ifelse(x == "", "none", x)
	}

	d <- data.frame(
		field_id = r1$id_field,
		country = "Madagascar",
		adm1 = "Alaotra Mangoro",
		location = r1$village,
		landscape_position = r1$soil,
		crop = "rice",
		is_survey = TRUE,
		on_farm = TRUE,
		irrigated = FALSE,
		field_size = area,
		planting_date = as.character(as.Date(r1$sow_date)),
		land_prep_method = ifelse(r1$tillage_system == "ca", "none", "conventional"),
		CA_years = as.numeric(gsub("Y|\\+", "", r1$CA_year)),
		OM_used = manure > 0,
		OM_type = ifelse(manure > 0, "unknown", "none"),
		OM_amount = manure,
		fertilizer_type = ifelse(is.na(urea + npk), NA, paste_used(urea > 0, npk > 0, c("urea", "NPK"))),
		fertilizer_amount = urea + npk,
		# NPK 11-22-16 is common for rice in Madagascar. https://agritrop.cirad.fr/539499/1/document_539499.pdf
		N_fertilizer = 0.46 * urea + 0.11 * npk,
		P_fertilizer = npk * 0.22 / 2.29,
		K_fertilizer = npk * 0.16 / 1.2051,
		herbicide_used = (r1$x24d == "Y") | (r1$glypho == "Y"),
		herbicide_product = paste_used(r1$x24d == "Y", r1$glypho == "Y", c("2,4-D", "glyphosate")),
		rain = r1$rain_cycle,
		yield = r1$yield,
		yield_part = "grain",
		yield_isfresh = TRUE
	)

	# Antsahamamy, Ambohimiarina and Ampitatsimo are from links in GitHub issue 1373, presumably by an author
	geo <- data.frame(
		location = c("Antsahamamy", "Ambohimiarina", "Ambohitsilaozana", "Ambongabe", "Ampitatsimo"),
		longitude = c(48.56, 48.179, 48.4657, 48.1885, 48.375),
		latitude = c(-17.515, -17.9325, -17.7014, -17.7067, -17.775),
		geo_uncertainty = c(2000, 75000, NA, NA, 2000),
		geo_from_source = FALSE,
		geo_source = c("Google Maps", "Google Maps", NA, NA, "Google Maps")
	)

	d <- merge(d, geo, by="location", all.x=TRUE)
	d <- d[order(d$field_id), ]

	wth <- data.frame(
		country = "Madagascar",
		adm1 = "Alaotra Mangoro",
		location = r2$village,
		station_id = r2$village,
		date = as.character(as.Date(r2$date)),
		prec = r2$rainfall
	)
	wth <- merge(wth, geo, by="location", all.x=TRUE)

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
