# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# Compilation of line means of ESWYT, HTWYT, IDYN and SAWYT nurseries that are already in carob, by nursery cycle.
# The site, sowing year and variety of 99% (ESWYT), 98% (IDYN), 96% (SAWYT) and 83% (HTWYT) of the records are in these.

carob_script <- function(path) {

"
Replication data for: Increased ranking change in wheat breeding under climate change

A standard quantitative genetic model was used to examine how genotype-environment interactions have changed over the past decades from four spring wheat trial data sets. The variability of cross interactions for yield from one year to another is explained in more than 70% by climatic factors.
"

issues <- "
	Reject? Secondary compilation of ESWYT, HTWYT, IDYN, and SAWYT trials that overlaps with individual CIMMYT nursery scripts in scripts/varieties_wheat/.
	No country column in the CSVs (678 unique global lat/lon sites).
	Corrupt values set to NA: 18 negative yields, heading < 25 d, anthesis < 30 d, maturity < 45 d, and dayofhar outside 45-365 d.
"

notes <- "
	Cleaned line means from four CIMMYT international spring wheat nurseries (ESWYT, HTWYT, IDYN, SAWYT) used in Xiong et al. (2021, Nature Plants, doi:10.1038/s41477-021-00988-w).
	yld is in t/ha, converted to kg/ha (* 1000); 18 negative yields (down to -0.074 t/ha) are set to NA.
	yearofsow and dayofsow give planting_date; dayofhar is days from sowing to harvest, so harvest_date = planting_date + round(dayofhar) for plausible 45-365 days.
	IDYN rows are durum wheat (variety_type = \"durum\"); other nurseries are spring bread wheat (variety_type = \"spring\").
	Missing: country, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer: not present in the compilation CSVs.
	Not processed: sim_head, sim_anth, sim_matu, matu1, head1: simulated/derived phenology columns.
	Not processed: head_mean, anth_mean, matu_mean: environment-level mean phenology.
	Not processed: *_sea, *_veg, *_rep, *_gfi weather summaries: seasonal/stage climate aggregates without units.
	Not processed: r_p: derived ranking/correlation index.
"

	uri <- "hdl:11529/10548836"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; METEOBLUE",
		publication = "doi:10.1038/s41477-021-00988-w",
		project = "ESWYT, HTWYT, IDYN, and SAWYT",
		design = NA,
		data_type = "compilation",
		treatment_vars = "variety_code",
		response_vars = "yield;heading_days;anthesis_days;maturity_days;harvest_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "ESWYT_ALL_LINES_clean_ARC5.csv"]
	f2 <- ff[basename(ff) == "HTWYT_ALL_LINES_clean_ARC5.csv"]
	f3 <- ff[basename(ff) == "IDYN_ALL_LINES_clean_ARC5.csv"]
	f4 <- ff[basename(ff) == "SAWYT_ALL_LINES_clean_ARC5.csv"]

	r1 <- read.csv(f1, check.names=FALSE, comment.char="", na.strings=c("NA", ""))
	r2 <- read.csv(f2, check.names=FALSE, comment.char="", na.strings=c("NA", ""))
	r3 <- read.csv(f3, check.names=FALSE, comment.char="", na.strings=c("NA", ""))
	r4 <- read.csv(f4, check.names=FALSE, comment.char="", na.strings=c("NA", ""))

	# Format one nursery compilation table (ESWYT, HTWYT, IDYN, or SAWYT)
	fmt_nursery <- function(r, nursery, vtype) {
		g <- trimws(as.character(r[["G!"]]))
		g[!nzchar(g)] <- NA_character_
		yr <- as.integer(r$yearofsow)
		sow <- as.integer(r$dayofsow)
		sow[!is.na(sow) & (sow < 1 | sow > 366)] <- NA_integer_
		pdate <- rep(NA_character_, length(yr))
		okp <- !is.na(yr) & !is.na(sow)
		pdate[okp] <- as.character(as.Date(paste0(yr[okp], "-01-01")) + (sow[okp] - 1))

		har_days <- as.numeric(r$dayofhar)
		har_days[!is.na(har_days) & (har_days < 45 | har_days > 365)] <- NA_real_
		hdate <- rep(NA_character_, length(pdate))
		okh <- !is.na(pdate) & !is.na(har_days)
		hdate[okh] <- as.character(as.Date(pdate[okh]) + as.integer(round(har_days[okh])))

		yld <- as.numeric(r$yld) * 1000
		yld[!is.na(yld) & yld < 0] <- NA_real_
		hd <- as.numeric(r$head)
		hd[!is.na(hd) & hd < 25] <- NA_real_
		ad <- as.numeric(r$anth)
		ad[!is.na(ad) & ad < 30] <- NA_real_
		md <- as.numeric(r$matu)
		md[!is.na(md) & md < 45] <- NA_real_

		data.frame(
			crop = "wheat",
			variety_type = vtype,
			variety_code = g,
			variety = sub("^[^_]+_", "", g),
			treatment = g,
			trial_id = paste(nursery, trimws(as.character(r[["E!"]])), r$year),
			yield = yld,
			yield_part = "grain",
			planting_date = pdate,
			harvest_date = hdate,
			heading_days = hd,
			anthesis_days = ad,
			maturity_days = md,
			harvest_days = har_days,
			latitude = as.numeric(r$lat),
			longitude = as.numeric(r$lon),
			geo_from_source = !is.na(r$lat) & !is.na(r$lon),
			on_farm = FALSE,
			is_survey = FALSE
		)
	}

	d1 <- fmt_nursery(r1, "ESWYT", "spring")
	d2 <- fmt_nursery(r2, "HTWYT", "spring")
	d3 <- fmt_nursery(r3, "IDYN", "durum")
	d4 <- fmt_nursery(r4, "SAWYT", "spring")

	d <- rbind(d1, d2, d3, d4)
	d <- d[!is.na(d$variety_code) | !is.na(d$yield), ]
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
