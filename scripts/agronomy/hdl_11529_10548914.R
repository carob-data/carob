# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Phosphorus: 60 kg P2O5/ha is given for all plots, with SSP "instead of DAP" in the N0 plots. The paper does not repeat the P2O5 rate for SSP, so 60 kg P2O5/ha is assumed for N0.
# previous_crop = wheat is set for all treatments (maize-wheat system; Table 1 names "previous wheat residue" for the residue-retained plots). The paper does not state it plot by plot.
# Straw (y_residue) and biological yield (y_total) are sun-dried (Methods 2.6.7); the moisture content is not reported. y_total is cobs + stover.
# harvest_date is not in the data. The paper gives the cropping periods June 15 - October 10, 2018 and June 20 - October 13, 2019 (Results 3.1), but does not say these end at harvest, so it is not used.
# Biological yield (y_total): the means of the replicates are 4-6% lower than the two-year means in Table 4 of the paper for every treatment (for example 5.05 vs 5.33 t/ha for N0-PCA+). The 2018 "Mean" column of the workbook is about half of the mean of its replicates. The replicates are used.
# seed_weight of N0-CA+ differs from Table 3b: workbook 19.6 (2018) and 19.1 (2019) g per 100 grains vs 18.8 and 19.6 in the paper. The workbook values are used.

## NOTES
# Yield, straw yield, biological yield, yield components and grain/stover N uptake are the 2018 and 2019 replicate columns (R1-R3).
# The second N uptake block (Excel row 207) is titled "2018 N Uptake" but holds the 2019 values (matches the 2019 columns of Table 5 of the paper), so it is assigned to 2019.
# Treatment codes are the workbook's notation (Table 1). N0, N120, N150 are total N rates in kg/ha.
# PCA+ is partial CA without residue and subsurface drip (SSD). CA+ is residue-retained CA and SSD. CA is residue-retained CA with furrow irrigation. CT is conventional tillage, residue removed, furrow irrigation.
# Residue retention is 25% of the residue of the previous wheat crop (Table 1 and Methods 2.5). The mass is not given, so residue_prevcrop_used = TRUE means partial retention.
# Associated publication: Patra et al. (2023), Agricultural Water Management 283, 108308, doi:10.1016/j.agwat.2023.108308. The site is the BISA-CIMMYT research farm, Ladhowal, Ludhiana, Punjab, India.
# Coordinates are from Methods 2.1 of the paper (30.99 N, 75.44 E), reported to 0.01 degrees (about 1 km).
# y_residue of N150-CA+ in 2019 is 12.26 t/ha in the workbook vs 12.24 in Table 4 of the paper. The workbook value is used.
# The other processed variables (yield, y_residue, cob_density, cob length and girth, grains per row and cob, grain and stover N uptake) match Tables 3a, 3b, 4 and 5 of the paper (yearly means) to the printed rounding.
# N_splits counts the basal DAP plus the urea splits (SSD: 1 + 4 fertigations = 5; furrow-irrigated: 1 + 2 top-dressings = 3). N0 plots = 0.
# The paper does not say which fertilizer was used for N in the N0 plots, because none was applied; fertilizer_type for N0 is "SSP;KCl".

## NEW VARIABLES
# cob_length_: maize cob length (cm)
# cob_girth_: maize cob girth (cm)
# kernel_rows_: number of kernel rows per cob
# grains_per_row_: number of grains per row on the cob
# grains_per_cob_: number of grains per cob
# grain_N_uptake_: grain nitrogen uptake (kg N/ha)
# residue_N_uptake_: stover nitrogen uptake (kg N/ha)

## NOT PROCESSED
# Workbook, Sheet1: specific leaf nitrogen, photosynthesis, transpiration, PWUE and PNUE blocks (physiological measurements at knee-high and silking).
# Total water input and water productivity (total and irrigation) blocks; the water amounts are in the script (irrigation_amount, rain).
# Protein yield, vegetative N uptake and its remobilization, and the economics blocks.
# Residue mass (not given).
# Paper only: LAI, fIPAR, dry matter accumulation, soil pH/EC (given as a range), N use efficiency, daily weather.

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
		# Methods 2.3: randomized complete block design with three replications
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;land_prep_method;irrigation_method;residue_prevcrop_used",
		response_vars = "yield;y_residue;y_total;cob_density;seed_weight;cob_length_;cob_girth_;kernel_rows_;grains_per_row_;grains_per_cob_;grain_N_uptake_;residue_N_uptake_",
		carob_contributor = "Kudzaishe M. Muzata",
		carob_date = "2026-12-11",
		carob_LLM = "Gemini 4 Neon; Claude Sonnet 5.5",
		carob_completion = 80,
		carob_effort = 3
	)

	f <- ff[basename(ff) == "AGWAT_Kiran_Data.xlsx"]
	# col_names=FALSE so that the rows of m are the rows in Excel
	r <- carobiner::read.excel(f, sheet="Sheet1", col_names=FALSE, col_types="text")
	m <- as.matrix(r)

	# Treatment definitions (Table 1 of the paper) are at the top of the sheet.
	# The treatment code (column F) is sometimes on the row below the factor levels (columns A-E).
	first_block <- which(m[, 1] == "Treatment")[1]
	code_rows <- which(grepl("^N[0-9]", m[, 6]))
	code_rows <- code_rows[code_rows < first_block]
	fact_rows <- code_rows
	no_n <- is.na(m[code_rows, 5])
	fact_rows[no_n] <- code_rows[no_n] - 1

	tillage <- m[fact_rows, 1]
	residue <- m[fact_rows, 2]
	irrig <- m[fact_rows, 3]

	land_prep_method <- rep(NA_character_, length(tillage))
	land_prep_method[grepl("^(PB|Permanent Bed)", tillage)] <- "permanent beds"
	land_prep_method[grepl("^Conventional", tillage)] <- "conventional"

	# WR = with residue (25% of the previous wheat residue retained); NR = no residue
	residue_prevcrop_used <- rep(NA, length(residue))
	residue_prevcrop_used[grepl("WR", residue)] <- TRUE
	residue_prevcrop_used[grepl("NR", residue)] <- FALSE

	# SSD = subsurface drip; FI = furrow irrigation
	irrigation_method <- rep(NA_character_, length(irrig))
	irrigation_method[grepl("SSD", irrig)] <- "subsurface drip"
	irrigation_method[grepl("FI|Furrow", irrig)] <- "furrow"

	facts <- data.frame(
		treatment = m[code_rows, 6],
		N_fertilizer = as.numeric(m[fact_rows, 5]),
		land_prep_method = land_prep_method,
		residue_prevcrop_used = residue_prevcrop_used,
		irrigation_method = irrigation_method
	)
	stopifnot(nrow(facts) == 8, !anyNA(facts))

	# Methods 2.5: N0 plots got SSP instead of DAP; the other plots got DAP at sowing and urea later.
	# In all plots, MOP (= KCl) was applied at sowing.
	n0 <- facts$N_fertilizer == 0
	facts$fertilizer_type <- NA_character_
	facts$fertilizer_type[n0] <- "SSP;KCl"
	facts$fertilizer_type[!n0] <- "DAP;urea;KCl"

	# Methods 2.5: basal DAP, then 4 equal fertigations (SSD) or 2 top-dressings (FI).
	facts$N_splits <- NA_integer_
	facts$N_splits[n0] <- 0L
	facts$N_splits[!n0 & facts$irrigation_method == "subsurface drip"] <- 5L
	facts$N_splits[!n0 & facts$irrigation_method == "furrow"] <- 3L

	# Methods 2.4 (number and total amount of irrigations per year and irrigation method)
	# The amounts match the "Irrigation water input" columns of the workbook.
	irr <- data.frame(
		irrigation_method = c("subsurface drip", "subsurface drip", "furrow", "furrow"),
		year = c("2018", "2019", "2018", "2019"),
		irrigation_number = c(9L, 14L, 4L, 6L),
		irrigation_amount = c(90, 140, 200, 300)
	)

	# Methods 2.5: sowing dates. Results 3.1: seasonal rainfall (the workbook total water input = rain + irrigation)
	seasons <- data.frame(
		year = c("2018", "2019"),
		planting_date = c("2018-06-15", "2019-06-20"),
		rain = c(723.9, 488.2)
	)

	# Reads one block of the workbook: one row per treatment, three replicates per variable.
	# hdr_row is the row with the variable names; cols are the first (R1) column of each variable.
	read_block <- function(hdr_row, cols, year) {
		out <- list()
		k <- hdr_row + 2
		while (k <= nrow(m) && grepl("^N[0-9]", m[k, 2])) {
			for (rep in 1:3) {
				x <- as.numeric(m[k, cols + rep - 1])
				names(x) <- names(cols)
				out[[length(out) + 1]] <- data.frame(treatment=m[k, 2], rep=rep, year=year, t(x))
			}
			k <- k + 1
		}
		do.call(rbind, out)
	}

	# The 2018 block comes first in the sheet. The yield blocks are titled with the year.
	ytitle <- which(grepl("^Yield data", m[, 2]))
	stopifnot(m[ytitle, 2] == c("Yield data 2018", "Yield data 2019"))
	gy <- which(m[, 3] == "Grain yield (t/ha)")
	cb <- which(m[, 3] == "Cobs ('000/ha)")
	nu <- which(m[, 3] == "Grain uptake (kg/ha)")
	stopifnot(length(gy) == 2, length(cb) == 2, length(nu) == 2)
	stopifnot(cb[1] > ytitle[1], gy[1] > ytitle[1], gy[1] < ytitle[2], cb[2] > ytitle[2], gy[2] > ytitle[2])

	yrs <- c("2018", "2019")
	d <- list()
	for (i in 1:2) {
		d1 <- read_block(gy[i], c(yield=3, y_residue=7, y_total=11), yrs[i])
		d2 <- read_block(cb[i], c(cob_density=3, cob_length_=7, cob_girth_=11, kernel_rows_=15, grains_per_row_=19, grains_per_cob_=23, seed_weight=27), yrs[i])
		d3 <- read_block(nu[i], c(grain_N_uptake_=3, residue_N_uptake_=7), yrs[i])
		k <- c("treatment", "rep", "year")
		d1 <- merge(d1, d2, by=k, all=TRUE)
		d[[i]] <- merge(d1, d3, by=k, all=TRUE)
	}
	d <- do.call(rbind, d)
	stopifnot(nrow(d) == 48, !anyDuplicated(d[, c("treatment", "rep", "year")]))

	# t/ha to kg/ha
	d$yield <- d$yield * 1000
	d$y_residue <- d$y_residue * 1000
	d$y_total <- d$y_total * 1000
	# '000 cobs/ha to cobs/ha
	d$cob_density <- d$cob_density * 1000
	# 100-grain weight (g) to 1000-grain weight (g)
	d$seed_weight <- d$seed_weight * 10

	d <- merge(d, facts, by="treatment", all.x=TRUE)
	d <- merge(d, irr, by=c("irrigation_method", "year"), all.x=TRUE)
	d <- merge(d, seasons, by="year", all.x=TRUE)
	stopifnot(nrow(d) == 48, !anyNA(d$N_fertilizer), !anyNA(d$irrigation_amount), !anyNA(d$planting_date))

	d$country <- "India"
	d$adm1 <- "Punjab"
	d$adm2 <- "Ludhiana"
	d$location <- "Ladhowal"
	d$site <- "BISA-CIMMYT research farm"
	# Methods 2.1 of the paper
	d$latitude <- 30.99
	d$longitude <- 75.44
	d$geo_from_source <- TRUE

	d$trial_id <- as.character(as.integer(as.factor(d$year)))
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$crop <- "maize"
	d$yield_part <- "grain"
	# Methods 2.6.7: grain yield adjusted to 14.5% moisture
	d$yield_moisture <- 14.5
	# Methods 2.5: hybrid P3396, 20 kg seed/ha
	d$variety <- "P3396"
	d$seed_rate <- 20
	# Methods 2.5: plant-to-plant 20 cm, one row per bed, bed (row) spacing 67.5 cm (Methods 2.4)
	d$row_spacing <- 67.5
	d$plant_spacing <- 20
	# Methods 2.3: area of each plot m2
	d$plot_area <- 80.8
	# Methods 2.5: previous crop is wheat (maize-wheat system), see ISSUES
	d$previous_crop <- "wheat"
	# Methods 2.1
	d$soil_type <- "Typic Haplustept"
	d$soil_texture <- "sandy loam"

	# Methods 2.5: all plots got 60 kg P2O5/ha (DAP; SSP in N0 plots) and 30 kg K2O/ha (MOP)
	d$P_fertilizer <- 60 / 2.29
	d$K_fertilizer <- 30 / 1.2051

	# same treatment order as in Table 1, within each year
	d <- d[order(d$year, match(d$treatment, facts$treatment), d$rep), ]
	d$year <- NULL

	carobiner::write_files(path, meta, d)
}
