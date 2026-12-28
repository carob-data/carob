# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cob_length: maize cob length (cm)
# cob_girth: maize cob girth (cm)
# kernel_rows: number of kernel rows per cob
# grains_per_row: number of grains per row on the cob
# grains_per_cob: number of grains per cob

carob_script <- function(path) {

"
Appraisal of complementarity of subsurface drip fertigation and conservation agriculture for physiological performance and water economy of maize

The Indo-Gangetic Plains (IGP) in north-west (NW) India are facing a severe decline in ground water due to 
prevalent rice-based cropping systems. To combat this issue, conservation agriculture (CA) with an alternative 
crop/s, such as maize, is being promoted. Recently, surface drip fertigation has also been evaluated as a viable 
option to address low-nutrient use efficiency and water scarcity problems for cereals. While the individual 
benefits of CA and sub-surface drip (SSD) irrigation on water economy are well-established, information 
regarding their combined effect in cereal-based systems is lacking. Therefore, we conducted a two-year field 
experiment in maize, under an ongoing CA-based maize-wheat system, to evaluate the complementarity of CA 
with SSD irrigation through two technological interventions–– CA+ (residue retained CA + SSD), PCA+ (partial 
CA without residue + SSD) – at different N rates (0, 120 and 150 kg N ha-1) in comparison to traditional furrow 
irrigated (FI) CA and conventional tillage (CT) at 120 kg N ha-1. Our results showed that CA+ had the highest 
grain yield (8.2 t ha-1), followed by PCA+ (8.1 t ha-1). The grain yield under CA+ at 150 kg N ha-1 was 27% and 
30% higher than CA and CT, respectively. Even at the same N level (120 kg N ha-1), CA+ outperformed CA and 
CT by 16% and 18%, respectively. The physiological performance of maize also revealed that CA+ based plots 
with 120 kg N ha-1 had 12% and 3% higher photosynthesis rate at knee-high and silking, respectively compared 
to FI-CA and CT. Overall, compared to the FI-CA and CT, SSD-based CA+ and PCA+ saved 54% irrigation water 
and increased water productivity (WP) by more than twice. Similarly, a greater number of split N application 
through fertigation in PCA+ and CA+ increased agronomic nitrogen use efficiency (NUE) and recover efficiency 
by 8–19% and 14–25%, respectively. Net returns from PCA+ and CA+ at 150 kg N ha-1 were significantly higher 
by US$ 491 and 456, respectively than the FI-CA and CT treatments. Therefore, CA coupled with SSD provided 
tangible benefits in terms of yield, irrigation water saving, WP, NUE and profitability. Efforts should be directed 
towards increasing farmers’ awareness of the benefits of such promising technology for the cultivating food 
grains and commercial crops such as maize. Concurrently, government support and strict policies are required to 
enhance the system adaptability.
"

issues <- "
	Total biomass by replicate is 4 to 6 percent lower than in Table 4 of the paper. The means for 2018 in the sheet are half of the replicate means.
	Seed weight of N0-CA+ is 19.6 and 19.1 g per 100 grains in the sheet, but 18.8 and 19.6 in Table 3b.
	Not clear if N0 plots, which got SSP instead of DAP, had the same P rate (60 kg P2O5 per ha is used).
	In the finished script for hdl:11529/10548767 the 'Eq' treatments have 23.5 kg N per ha less than here (basal N left out).
"

notes <- "
	Methods from Patra et al. (2023).
	duplicate_in: the 24 records of 2019 are also in hdl:11529/10548767, with the same yields.
	N fertilizer is 23.5 kg per ha with DAP at sowing. The rest is urea: 4 splits by fertigation, or 2 by top dressing.
	harvest_date is the end of the cropping period in the paper.
	The second block with N uptake is also labeled 2018. It has the values of 2019 in Table 5.
	Biomass was sun-dried, and includes the cobs. Therefore it is more than grain plus stover.
	25 percent of the wheat residue was kept; the amount is not given.
	NOT PROCESSED: leaf area, light interception, dry matter, leaf N, and photosynthesis (means of two years).
	NOT PROCESSED: water productivity, protein yield, and N remobilization (computed from other variables).
"

	uri <- "hdl:11529/10548914"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICAR;IARI;CIMMYT;ICRISAT;IWMI;BISA",
		publication = "doi:10.1016/j.agwat.2023.108308",
		project = NA,
		design = "RCBD",
		data_type = "on-station experiment",
		treatment_vars = "N_fertilizer;land_prep_method;irrigation_method;residue_prevcrop_used;N_splits",
		response_vars = "yield;fwy_residue;fwy_total;cob_density;seed_weight;grain_N;residue_N;crop_N;net_benefit",
		related_to = "overlaps:hdl_11529_10548767",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "AGWAT_Kiran_Data.xlsx"]
	# col_names=FALSE so that the rows of m are the rows in Excel
	r <- carobiner::read.excel(f, sheet="Sheet1", col_names=FALSE, col_types="text")
	m <- as.matrix(r)

	# Treatment definitions (Table 1) are at the top of the sheet.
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

	# WR = with residue (25% of previous wheat residue); NR = no residue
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

	# Methods 2.5: N0 plots got SSP instead of DAP; other plots got DAP at sowing and urea later.
	# All plots got MOP (= KCl) at sowing.
	n0 <- facts$N_fertilizer == 0
	facts$fertilizer_type <- NA_character_
	facts$fertilizer_type[n0] <- "SSP;KCl"
	facts$fertilizer_type[!n0] <- "DAP;urea;KCl"

	# Methods 2.5: basal DAP, then 4 equal fertigations (SSD) or 2 top-dressings (FI).
	facts$N_splits <- NA_integer_
	facts$N_splits[n0] <- 0L
	facts$N_splits[!n0 & facts$irrigation_method == "subsurface drip"] <- 5L
	facts$N_splits[!n0 & facts$irrigation_method == "furrow"] <- 3L

	# SSD N was applied by fertigation; furrow N was basal DAP + urea top-dressings
	facts$fertilization_method <- NA_character_
	facts$fertilization_method[!n0 & facts$irrigation_method == "subsurface drip"] <- "fertigation"
	facts$fertilization_method[!n0 & facts$irrigation_method == "furrow"] <- "basal;top dressing"

	# Methods 2.4: number and total amount of irrigations (mm) by year and method
	# Amounts match the "Irrigation water input" columns of the workbook.
	irr <- data.frame(
		irrigation_method = c("subsurface drip", "subsurface drip", "furrow", "furrow"),
		year = c("2018", "2019", "2018", "2019"),
		irrigation_number = c(9L, 14L, 4L, 6L),
		irrigation_amount = c(90, 140, 200, 300)
	)

	# Methods 2.5: sowing dates. Results 3.1: cropping period end (= harvest_date) and seasonal rainfall.
	# Workbook total water input = rain + irrigation.
	seasons <- data.frame(
		year = c("2018", "2019"),
		planting_date = c("2018-06-15", "2019-06-20"),
		harvest_date = c("2018-10-10", "2019-10-13"),
		rain = c(723.9, 488.2)
	)

	# One block of the workbook: one row per treatment, three replicates per variable.
	# hdr_row has the variable names; cols are the first (R1) column of each variable.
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

	ytitle <- which(grepl("^Yield data", m[, 2]))
	stopifnot(m[ytitle, 2] == c("Yield data 2018", "Yield data 2019"))
	gy <- which(m[, 3] == "Grain yield (t/ha)")
	cb <- which(m[, 3] == "Cobs ('000/ha)")
	nu <- which(m[, 3] == "Grain uptake (kg/ha)")
	ec <- which(m[, 11] == "Gross return (INR)")
	stopifnot(length(gy) == 2, length(cb) == 2, length(nu) == 2, length(ec) == 2)
	stopifnot(cb[1] > ytitle[1], gy[1] > ytitle[1], gy[1] < ytitle[2], cb[2] > ytitle[2], gy[2] > ytitle[2])

	yrs <- c("2018", "2019")
	d <- list()
	for (i in 1:2) {
		d1 <- read_block(gy[i], c(yield=3, fwy_residue=7, fwy_total=11), yrs[i])
		d2 <- read_block(cb[i], c(cob_density=3, cob_length=7, cob_girth=11, kernel_rows=15, grains_per_row=19, grains_per_cob=23, seed_weight=27), yrs[i])
		d3 <- read_block(nu[i], c(grain_N_uptake=3, residue_N_uptake=7), yrs[i])
		d4 <- read_block(ec[i], c(crop_value=11, variable_cost=15, net_benefit=19), yrs[i])
		k <- c("treatment", "rep", "year")
		d1 <- merge(d1, d2, by=k, all=TRUE)
		d1 <- merge(d1, d3, by=k, all=TRUE)
		d[[i]] <- merge(d1, d4, by=k, all=TRUE)
	}
	d <- do.call(rbind, d)
	stopifnot(nrow(d) == 48, !anyDuplicated(d[, c("treatment", "rep", "year")]))

	# t/ha to kg/ha
	d$yield <- d$yield * 1000
	d$fwy_residue <- d$fwy_residue * 1000
	d$fwy_total <- d$fwy_total * 1000
	# '000 cobs/ha to cobs/ha
	d$cob_density <- d$cob_density * 1000
	# 100-grain weight (g) to 1000-grain weight (g)
	d$seed_weight <- d$seed_weight * 10
	# N uptake (kg/ha) -> content (mg/g); crop_N keeps aboveground uptake (kg/ha)
	d$crop_N <- d$grain_N_uptake + d$residue_N_uptake
	d$grain_N <- d$grain_N_uptake / d$yield * 1000
	d$residue_N <- d$residue_N_uptake / d$fwy_residue * 1000
	d$grain_N_uptake <- NULL
	d$residue_N_uptake <- NULL

	d <- merge(d, facts, by="treatment", all.x=TRUE)
	d <- merge(d, irr, by=c("irrigation_method", "year"), all.x=TRUE)
	d <- merge(d, seasons, by="year", all.x=TRUE)
	stopifnot(nrow(d) == 48, !anyNA(d$N_fertilizer), !anyNA(d$irrigation_amount), !anyNA(d$planting_date), !anyNA(d$harvest_date))

	d$country <- "India"
	d$adm1 <- "Punjab"
	d$adm2 <- "Ludhiana"
	d$location <- "Ladhowal"
	d$site <- "BISA-CIMMYT research farm"
	# Methods 2.1
	d$latitude <- 30.99
	d$longitude <- 75.44
	d$elevation <- 229
	d$geo_from_source <- TRUE

	d$currency <- "INR"
	d$trial_id <- paste0("Ladhowal_", d$year)
	d$plot_id <- paste(d$trial_id, d$treatment, d$rep, sep="_")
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
	# Methods 2.5: plant-to-plant 20 cm; Methods 2.4: one row per bed, bed spacing 67.5 cm
	d$row_spacing <- 67.5
	d$plant_spacing <- 20
	# Methods 2.3: plot area (m2)
	d$plot_area <- 80.8
	# Methods 2.5: previous crop is wheat (maize-wheat system)
	d$previous_crop <- "wheat"
	# Methods 2.1
	d$soil_type <- "Typic Haplustept"
	d$soil_texture <- "sandy loam"

	# Methods 2.5: all plots got 60 kg P2O5/ha (DAP; SSP in N0) and 30 kg K2O/ha (MOP)
	d$P_fertilizer <- 60 / 2.29
	d$K_fertilizer <- 30 / 1.2051

	# same treatment order as Table 1, within each year
	d <- d[order(d$year, match(d$treatment, facts$treatment), d$rep), ]
	d$year <- NULL

	# found by treatment, replicate and yield
	d$duplicate_in <- ifelse(substr(d$planting_date, 1, 4) == "2019", "hdl_11529_10548767", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
