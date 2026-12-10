# R script for "carob"
# license: GPL (>=3)

## NOTES
# Maize grain yield, straw yield, biological yield, yield components, and grain/stover N uptake are taken from the 2018 and 2019 replicate columns (R1-R3); means are not used.
# The second N uptake block (row 206) is labeled "2018 N Uptake" in the workbook but its values correspond to 2019 yields and are assigned to 2019.
# Treatment codes are the sheet's notation. N0, N120 and N150 are the N rates in the definition block (kg/ha).
# PCA+ is partial CA without residue and subsurface drip. CA+ is residue-retained CA and subsurface drip. CA is residue-retained CA with furrow irrigation. CT is conventional tillage, residue removed, furrow irrigation.
# The definition block says residue retention is 25% of the previous wheat residue. The mass is not given.
# Associated publication: Patra et al. (2023), Agricultural Water Management, doi:10.1016/j.agwat.2023.108308, conducted at the BISA-CIMMYT research farm, Ladhowal, Ludhiana, Punjab, India (30.99 N, 75.44 E; geo_from_source = FALSE because coordinates are not in the workbook).

## ISSUES
# Phosphorus and potassium rates are not in the sheet. Straw and biological yields are not labeled fresh or dry (stored as y_residue and y_total).
# Row 206 is mislabeled "2018 N Uptake" in the source workbook; assigned to 2019 based on block order and proportionality with 2019 yields.

## NEW VARIABLES
# cob_length_: maize cob length (cm)
# cob_girth_: maize cob girth / circumference (cm)
# kernel_rows_: number of kernel rows per cob
# grains_per_row_: number of grains per row on the cob
# grains_per_cob_: number of grains per cob
# grain_N_uptake_: grain nitrogen uptake (kg N/ha)
# residue_N_uptake_: stover nitrogen uptake (kg N/ha)

## NOT PROCESSED
# Specific leaf nitrogen, photosynthesis/transpiration, water productivity summary, protein yield, and economics blocks.
# Residue mass.


carob_script <- function(path) {

"
Appraisal of complementarity of subsurface drip fertigation and conservation agriculture for physiological performance and water economy of maize

The Indo-Gangetic Plains (IGP) in north-west (NW) India are facing a severe decline in ground water due to prevalent rice-based cropping systems. To combat this issue, conservation agriculture (CA) with an alternative crop/s, such as maize, is being promoted. Recently, surface drip fertigation has also been evaluated as a viable option to address low-nutrient use efficiency and water scarcity problems for cereals. While the individual benefits of CA and sub-surface drip (SSD) irrigation on water economy are well-established, information regarding their combined effect in cereal-based systems is lacking. Therefore, we conducted a two-year field experiment in maize, under an ongoing CA-based maize-wheat system, to evaluate the complementarity of CA with SSD irrigation through two technological interventions–– CA+ (residue retained CA + SSD), PCA+ (partial CA without residue + SSD) – at different N rates (0, 120 and 150 kg N ha-1) in comparison to traditional furrow irrigated (FI) CA and conventional tillage (CT) at 120 kg N ha-1.
"

	uri <- "hdl:11529/10548914"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.agwat.2023.108308",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;land_prep_method;irrigation_method;residue_prevcrop_used",
		response_vars = "yield;y_residue;y_total;cob_density;seed_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "AGWAT_Kiran_Data.xlsx"]
	m <- as.matrix(carobiner::read.excel(f, sheet="Sheet1", col_types="text"))

	# The notation sometimes sits on the row below the factor cells.
	code_rows <- which(!is.na(m[, 6]) & grepl("^N[0-9]", m[, 6]))
	code_rows <- code_rows[code_rows < which(m[, 1] == "Treatment")[1]]
	src <- code_rows
	blank_n <- is.na(m[code_rows, 5]) | !nzchar(m[code_rows, 5])
	src[blank_n] <- code_rows[blank_n] - 1
	tillage <- m[src, 1]
	residue_txt <- m[src, 2]
	irr_txt <- m[src, 3]
	land <- ifelse(grepl("Conventional", tillage), "conventional", "permanent beds")
	residue <- grepl("WR", residue_txt)
	water <- ifelse(grepl("SSD|Subsurface", irr_txt), "subsurface drip", "furrow")
	facts <- data.frame(
		treatment = m[code_rows, 6],
		N_fertilizer = as.numeric(m[src, 5]),
		land_prep_method = land,
		residue_prevcrop_used = residue,
		irrigation_method = water
	)

	read_block <- function(hdr_row, var_cols, year) {
		hdr <- m[hdr_row + 1, ]
		out <- list()
		for (k in seq.int(hdr_row + 2, nrow(m))) {
			trt <- m[k, 2]
			if (is.na(trt) || !nzchar(trt) || !grepl("^N[0-9]", trt)) break
			for (rnum in 1:3) {
				row <- list(treatment = trt, rep = rnum, planting_date = year)
				for (vn in names(var_cols)) {
					col0 <- var_cols[[vn]]
					row[[vn]] <- as.numeric(m[k, col0 + rnum - 1])
				}
				out[[length(out) + 1]] <- as.data.frame(row)
			}
		}
		do.call(rbind, out)
	}

	gy <- which(m == "Grain yield (t/ha)", arr.ind=TRUE)
	cb <- which(m == "Cobs ('000/ha)", arr.ind=TRUE)
	nu <- which(m == "Grain uptake (kg/ha)", arr.ind=TRUE)

	yrs <- c("2018", "2019")
	d_list <- lapply(1:2, function(idx) {
		yr <- yrs[idx]
		dy <- read_block(gy[idx, 1], list(yield = 3, y_residue = 7, y_total = 11), yr)
		dy$yield <- dy$yield * 1000
		dy$y_residue <- dy$y_residue * 1000
		dy$y_total <- dy$y_total * 1000
		dc <- read_block(cb[idx, 1], list(
			cob_density = 3, cob_length_ = 7, cob_girth_ = 11,
			kernel_rows_ = 15, grains_per_row_ = 19, grains_per_cob_ = 23, seed_weight = 27
		), yr)
		dc$cob_density <- dc$cob_density * 1000
		# 100-grain weight (g) -> 1000-grain weight (g)
		dc$seed_weight <- dc$seed_weight * 10
		dn <- read_block(nu[idx, 1], list(grain_N_uptake_ = 3, residue_N_uptake_ = 7), yr)
		res <- merge(dy, dc, by=c("treatment", "rep", "planting_date"), all=TRUE)
		merge(res, dn, by=c("treatment", "rep", "planting_date"), all=TRUE)
	})
	d <- do.call(rbind, d_list)
	d <- merge(d, facts, by="treatment", all.x=TRUE)
	d$country <- "India"
	d$adm1 <- "Punjab"
	d$adm2 <- "Ludhiana"
	d$location <- "Ladhowal"
	d$site <- "BISA-CIMMYT farm"
	d$latitude <- 30.99
	d$longitude <- 75.44
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$trial_id <- d$planting_date
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"

	carobiner::write_files(path, meta, d)
}
