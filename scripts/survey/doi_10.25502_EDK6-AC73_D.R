# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Increasing organic matter/carbon contents of soils is one option from a basket of strategies being proposed to offset climate change inducing greenhouse gas (GHG) emissions, under the auspices of the Paris-COP 4 per mille initiative. One of the complimentary practices to sequester carbon in soils on decadal timescales is amending it with biochar, a carbon rich byproduct of biomass gasification. In sub-Saharan Africa (SSA) there is widespread and close interplay of agrarian based economies and the use of biomass for fuel, which makes that the co-benefits of biochar production for agriculture and energy supply are explicitly different from the rest of the world. To date, the quantities of residues available from staple crops for biochar production, and their potential for carbon sequestration in farming systems of SSA have not been comprehensively investigated. Herein we assessed the productivity and usage of biomass waste from: maize, sorghum, rice, millet and groundnut crops; specifically quantifying straw, shanks, chaff and shells, based on measurements from multiple farmer fields and census/surveys in eastern Uganda"

issues <- "
	The source says 'millet'. Finger millet is assumed, as this is the common millet in this part of Uganda.
	The coordinates in the metadata of the source are about 190 km from the study area in the publication.
	It is not known if the fields were fertilized.
"

notes <- "
	Crop cuts in farmer fields. Each record is a sampling unit (quadrat) of 1 m2.
	The same study has data for five crops: doi:10.25502/CNE2-H823/D, EDK6-AC73/D, EERP-3F45/D, FBGW-1M42/D and z5dp-be17/d.
	yield is the oven-dry (60 C) weight, as reported.
	dmy_residue is straw; dmy_total also includes the grain and the chaff.
	The location is the center of the study area in the publication (0.75 to 1.083 N, 33.783 to 34.083 E).
	elevation is the middle of the range for the study area (910 to 1220 m).
	Planting and harvest months are from the season ('Feb-June'). The publication has harvests from May to July.
	NOT PROCESSED
	standard deviation of plant height, and the weights of the subsamples
"

	uri <- "doi:10.25502/EDK6-AC73/D"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;BOKU;MAK",
		publication = "doi:10.1002/eap.1984",
		project = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;dmy_residue",
		carob_completion = 100,
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-11-21",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA
	)

	f <- ff[basename(ff) == "millet_biomass_sampling.csv"]
	r <- read.csv(f, fileEncoding = "UTF-8-BOM")

	d <- data.frame(
		# a field in one season
		trial_id = paste0(r$Plot_ID, "_", c(2016, 2017)[r$Season]),
		field_id = r$Plot_ID,
		plot_id = r$Quadrant_ID,
		plot_area = r$Quadrantaream2,
		field_size = r$Plot_area_ha,
		country = "Uganda",
		location = "Lake Kyoga Basin",
		longitude = 33.9333,
		latitude = 0.9167,
		geo_from_source = FALSE,
		geo_uncertainty = 25000,
		geo_source = "doi:10.1002/eap.1984",
		elevation = 1065,
		crop = "finger millet",
		planting_date = c("2016-02", "2017-02")[r$Season],
		harvest_date = c("2016-06", "2017-06")[r$Season],
		plant_density = 10000 * r$Density_plant_m_2 / r$Quadrantaream2,
		plant_height = 100 * r$Avg_Hgt_in_quadrant_m,
		yield = 1000 * r$Yield_grain_dry_ton_ha_1,
		dmy_residue = 1000 * r$Yield_straw_dry_ton_ha_1
	)

	chaff <- 1000 * r$Yield_chaff_dry_ton_ha_1
	d$dmy_total <- d$yield + d$dmy_residue + chaff
	d$harvest_index <- 100 * d$yield / d$dmy_total

	# kg per quadrat to kg/ha
	d$fwy_residue <- 10000 * r$Total_straw_fresh_in_quadrant_Kg / d$plot_area
	# panicles
	d$fwy_storage <- 10000 * r$Total_Panicle_fresh_in_quadrant_Kg / d$plot_area

	# the size is only given for the first quadrat of a field
	u <- na.omit(d[, c("field_id", "field_size")])
	d$field_size <- u$field_size[match(d$field_id, u$field_id)]

	d$yield_part <- "grain"
	# oven-dry
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$irrigated <- NA
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- NA_real_

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
