# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cob_length: maize cob length (cm)
# kernel_rows: number of kernel rows per cob
# grains_per_cob: number of grains per cob

carob_script <- function(path) {

"
6.4- Rabi (winter) crops-all nodes- Validation trials-Choochbehar-West Bengal

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory validation trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	HD2733 and HD2967 are given as varieties, but these are wheat varieties. The maize hybrids are not known.
	The 14 plots in Durganagar and Mansai have opposite treatment labels here and in hdl:11529/10547969.
	One plot in Falimari has a much higher stover yield than the others (11.9 t per ha).
"

notes <- "
	Validation trial with maize in Cooch Behar, rabi 2014-15 (sheet Opp-Maize), with (CT) and without tillage (ZT).
	duplicate_of: the 12 plots in Durganagar and 2 in Mansai are also in hdl:11529/10547969 (sites 602-608, 661 and 662), with the same grain yields.
	Grain and stover are air-dried; the moisture content is not given.
	Samples of 2 m2 were harvested. rep is the number of the farmer.
	Coordinates are the centroid of the district.
	MISSING: fertilizer, irrigation, variety, planting and harvest dates.
"

	uri <- "hdl:11529/10548010"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT; UBKV",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield;fwy_residue;fwy_total;seed_weight;plant_height",
		related_to = "overlaps:hdl_11529_10547969",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Rabi 2014-15-validation trials-all nodes-Choochbehar.xlsx"]
	r <- carobiner::read.excel(f, sheet="Opp-Maize")
	r <- r[!is.na(r$VAR), ]

	d <- data.frame(
		country = "India",
		adm1 = "West Bengal",
		adm2 = "Cooch Behar",
		location = c(DURGANAGAR="Durganagar", MANSAI="Mansai", FOLIMARI="Falimari", GHUGUMARI="Ghughumari")[r$NODE],
		latitude = 26.324,
		longitude = 89.448,
		geo_from_source = FALSE,
		geo_uncertainty = 15000,
		rep = as.integer(r$REP),
		crop = "maize",
		crop_rotation = "rice;maize",
		season = "rabi",
		planting_date = "2014",
		treatment = r$TILLAGE,
		land_prep_method = ifelse(r$TILLAGE == "CT", "conventional", "none"),
		yield_part = "grain",
		yield = r$`Gy(t/ha)` * 1000,
		yield_moisture = as.numeric(NA),
		yield_isfresh = TRUE,
		fwy_residue = r$`Stover yield (t/ha)` * 1000,
		fwy_total = r$`Biomass (t/ha)` * 1000,
		harvest_index = r$HI * 100,
		plant_height = r$HEIGHT...5,
		seed_weight = r$`1000 GR WEIGHT...14`,
		shelling_percentage = 100 * r$`GRAIN WT...7` / r$`COB+GRAIN...6`,
		cob_length = r$`LENGTH OF COB...11`,
		kernel_rows = r$`NO. OF ROWS...10`,
		grains_per_cob = r$`NO, OF GRAINS...12`,
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$trial_id <- paste0("validation_maize_", d$location, "_2014")
	d$plot_id <- paste(d$trial_id, d$rep, d$treatment, sep="_")
	d$field_id <- paste(d$location, d$rep, sep="_")

	# found by their grain yields, that are the same for all plots in these communities
	d$duplicate_of <- ifelse(d$location %in% c("Durganagar", "Mansai"), "hdl_11529_10547969", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
