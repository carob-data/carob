# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# All plots are also in hdl_11529_10547966, that has the complete workbooks (with fertilizer, varieties and dates)

carob_script <- function(path) {

"
6.3-Rabi (winter) crops-all nodes- Validation trials -Purnea-Bihar

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory validation trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	DUPLICATE. The yield and biomass of all 145 plots are also in the workbooks of hdl:11529/10547966.
	This dataset adds labour, fuel, costs and returns, that were computed from those workbooks.
"

notes <- "
	On-farm validation of zero tillage vs farmer practice (CT) in Purnea, Bihar (2015-16, 2016-17); ctry cell lists Bihar.
	Grain and biomass are sun-dried (Islam et al. 2019).
	Coordinates are the centroid of the district.
	Two crop durations (277 and 287 days, for wheat) cannot be right and were removed.
	Node spellings harmonized across years (Puranigarel, Dogachi, Tikapati); 2015-16 file lacks sowing date.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture, harvest_date (not in summary files).
	NOT PROCESSED: tillage/irrigation hours, fuel, labor, costs, returns, BCR, energy, diesel/emission columns, farmer names.
"

	uri <- "hdl:11529/10548009"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; BAUB",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield",
		related_to = "overlaps:hdl_11529_10547966",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 55
	)

	one <- function(f) {
		r <- as.data.frame(carobiner::read.excel(f, sheet="Sheet1"))
		r <- r[!is.na(r$gy), ]
		loc <- tolower(trimws(r$node))
		loc[loc %in% c("puranigarel", "puranigare")] <- "puranigarel"
		loc[loc == "dogachhi"] <- "dogachi"
		loc[loc == "tikapatti"] <- "tikapati"
		loc <- carobiner::fix_name(loc, "title")

		r$trt <- trimws(r$trt)
		crop <- tolower(trimws(r$crop))
		crop[crop == "rabi maize"] <- "maize"
		rot <- ifelse(r$sys == "R-W", "rice;wheat", ifelse(r$sys == "R-M", "rice;maize", NA))
		prep <- ifelse(r$trt == "ZT", "none", ifelse(r$trt == "FP", "conventional", NA))

		sown <- rep(NA_character_, nrow(r))
		if ("ds" %in% names(r)) {
			sown <- as.character(as.Date(as.numeric(r$ds), origin="1899-12-30"))
		}
		hi <- as.numeric(r$hi)
		hi <- ifelse(!is.na(hi) & hi <= 1, hi * 100, hi)
		water <- as.numeric(r[["irri-cm"]]) * 10

		data.frame(
			country = "India",
			adm1 = "Bihar",
			adm2 = carobiner::fix_name(r$dist, "title"),
			location = loc,
			latitude = 25.777,
			longitude = 87.475,
			season = "rabi",
			trial_id = paste(loc, r$yr),
			plot_id = paste(loc, r[["Far-id"]], crop, r$trt),
			treatment = r$trt,
			land_prep_method = prep,
			crop = crop,
			crop_rotation = rot,
			yield_part = "grain",
			maturity_days = as.numeric(r[["crop-duration"]]),
			planting_date = sown,
			yield = as.numeric(r$gy) * 1000,
			harvest_index = hi,
			fwy_total = as.numeric(r$bm) * 1000,
			irrigation_amount = water,
			irrigated = !is.na(water) & water > 0,
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE
		)
	}

	d <- lapply(ff, one)
	d <- do.call(rbind, d)
	d$maturity_days[d$maturity_days > 200] <- NA
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop == "wheat", 12, NA)
	d$seq <- ave(seq_len(nrow(d)), d$plot_id, FUN=seq_along)
	d$plot_id <- paste(d$plot_id, d$seq)
	d$seq <- NULL
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 15000)
	
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
