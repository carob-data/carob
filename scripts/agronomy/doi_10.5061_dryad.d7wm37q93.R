# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data from: Phosphorus budgets of intensively managed row crops at a long-term agroecosystem research site in the upper US Midwest

Phosphorus (P) budgets for cropping systems provide insights for keeping soil P at optimal levels for crops while avoiding excess inputs. We quantified 12 years of P inputs (fertilizer and atmospheric deposition) and outputs (harvest and leaching losses) for replicated maize (Zea mays L.)—soybean (Glycine max L.)—wheat (Triticum aestivum) crop rotations under conventional, no-till, reduced input, and biologically based (organic without compost or manure) management systems at the Kellogg Biological Station LTAR site in southwest Michigan. Conventional, no-till, and reduced input systems were fertilized between 13 and 50 kg P ha−1 depending on year. Soil test phosphorus (STP) was measured at 0- to 25-cm depth every autumn. Leached P was measured as dissolved P in the soil solution sampled beneath the rooting depth and combined with modeled percolation. Fertilization and harvest were the predominant P fluxes in the fertilized systems, whereas only harvest dominated P flux in the unfertilized organic system. Leaching losses were minor terms in the budgets, but leachate concentrations were nevertheless close to the range of concern for downstream eutrophication. Over the 12-year study period, the organic system exhibited a negative P balance (−82.0 kg P ha−1), coinciding with suboptimal STP levels, suggesting a need for P supplementation. In contrast, the fertilized systems showed positive P balances (mean: 70.1 kg P ha−1) with STP levels well above agronomic optima. Results underscore the importance of tailored P management strategies to sustain crop productivity while mitigating environmental impacts.
"

issues <- "
	UAN 28% rows in file 1 omit numeric N rates (given only in free-text comments); N_fertilizer is NA in those plot-years.
	Potash (0-0-60) k_rate_kg_ha in file 1 is ~0.30x product rate instead of ~0.50x; kept as reported.
"

notes <- "
	KBS LTER MCSE maize-soybean-wheat rotation (2008-2019), 4 systems x 5 reps = 240 plot-years; T1/T3/T4 conventionally tilled, T2 no-till.
	Fertilizer events in file 1 were aggregated per plot-year (excluding herbicides, water, prairie-strip seeding, and microplot-only applications).
	TSP (0-46-0) p_rate_kg_ha in file 1 was reported as P2O5 (0.45-0.46x product rate) and converted to elemental P (/2.29); MAP and 19-17-0 were already elemental P.
	Ammonium thiosulfate (11-0-0-26) had erroneous P and K entries (8 kg/ha) in file 1; reset to 0 P and 0 K.
	Grain yield standardized to 15% moisture (maize) and 13% (wheat, soybean) per file 2 header; wheat straw stored as y_residue (moisture unstated).
	File 4 row 345 (2018 biologically based soybean R5, 0.04% P) was mislabelled grain and recoded to stover.
	File 7 header says milligramsPerGram but values (10-85) are Bray-1 soil P in mg/kg.
	Not processed: 2._Grain_yield_of_maize__wheat_and_soybean_no_terms.csv: whole_plot_yield (diluted by prairie strip area) and bu/acre duplicates.
	Not processed: 5._drainage.csv: modeled drainage (not measured field data).
	Not processed: 6._Dissolved_P_concentration.csv: lysimeter soil-solution dissolved P (mg/L), no terminag variable.
"

	uri <- "doi:10.5061/dryad.d7wm37q93"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "MSU",
		publication = "doi:10.1002/jeq2.70000",
		project = "KBS LTER",
		carob_effort = NA,
		carob_date = "2026-05-11",
		design = NA,
		data_type = "experiment",
		treatment_vars = "P_fertilizer;land_prep_method",
		response_vars = "yield;y_residue;grain_P;residue_P;soil_P",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "1._Nitrogen_and_phosphorus_fertilization_no_terms.csv"]
	f2 <- ff[basename(ff) == "2._Grain_yield_of_maize__wheat_and_soybean_no_terms.csv"]
	f3 <- ff[basename(ff) == "3._stover_yield_of_wheat_no_terms.csv"]
	f4 <- ff[basename(ff) == "4._Plant_tissue_phosphorus_concentration.csv"]
	f7 <- ff[basename(ff) == "7._Soil_test_phosphorus_concentration_no_terms.csv"]

	r1 <- read.csv(f1, na="", skip=17)
	r2 <- read.csv(f2, skip=21)[-1, ]
	r3 <- read.csv(f3, skip=12)[-1, ]
	r4 <- read.csv(f4, skip=1)
	r7 <- read.csv(f7, skip=10)

	# 1. Grain yield (base table: 240 plot-years = 12 years x 4 treatments x 5 reps)
	crop2 <- ifelse(r2$Crop == "Triticum aestivum L.", "wheat",
		ifelse(r2$Crop == "Zea mays L.", "maize",
		ifelse(r2$Crop == "Glycine max L.", "soybean", NA)))

	d2 <- data.frame(
		planting_date = as.character(r2$Year),
		harvest_date = as.character(as.Date(r2$Date, "%m/%d/%Y")),
		treatment = trimws(r2$Treatment),
		rep = as.integer(substr(r2$Replicate, 2, 2)),
		crop = crop2,
		yield = as.numeric(r2$crop_only_yield_kg_ha),
		# per file 2 header: corn 15% from 2001 onward; wheat and soybean 13%
		yield_moisture = ifelse(crop2 == "maize", 15, 13),
		yield_part = ifelse(crop2 == "soybean", "seed", "grain")
	)

	# 2. Annual fertilizer totals per plot-year (excluding prairie strips, herbicides, water, lime=0, and microplot-only apps)
	rf <- r1[!grepl("P$", r1$plot) &
		!grepl("Herbicide|H2O|Dual|custom mix|lime", r1$material) &
		!grepl("microplot area only|No fertilizer applied to T4 main", r1$comment, ignore.case=TRUE), ]
	rf$source <- NULL
	rf <- unique(rf)
	rf$planting_date <- substr(as.Date(rf$obs_date, "%m/%d/%Y"), 1, 4)
	rf$rep <- as.integer(substr(rf$replicate, 2, 2))
	rf$treatment <- trimws(rf$treatment)
	# TSP (0-46-0) p_rate_kg_ha is P2O5 (0.45-0.46x product rate) -> elemental P
	is_tsp <- grepl("0-46-0", rf$material)
	rf$p_rate_kg_ha[is_tsp] <- rf$p_rate_kg_ha[is_tsp] / 2.29
	# Ammonium thiosulfate (11-0-0-26) contains N and S only; raw CSV had erroneous P=8, K=8
	is_ats11 <- grepl("11-0-0-26", rf$material)
	rf$p_rate_kg_ha[is_ats11] <- 0
	rf$k_rate_kg_ha[is_ats11] <- 0
	# Map materials to terminag fertilizer_type
	rf$ftype <- ifelse(grepl("0-46-0", rf$material), "TSP",
		ifelse(grepl("19-17-0", rf$material), "NP",
		ifelse(grepl("UAN", rf$material), "UAN",
		ifelse(grepl("Ammonium sulfate", rf$material), "DAS",
		ifelse(grepl("11-52-0", rf$material), "MAP",
		ifelse(grepl("potash", rf$material), "KCl",
		ifelse(grepl("11-0-0-26|12-0-0-26", rf$material), "ATS",
		ifelse(grepl("Sulfur", rf$material), "S", "unknown"))))))))
	# Exclude biologically based UAN rows that have NA rate (no fertilizer applied to T4 main plots)
	rf <- rf[!(rf$treatment == "biologically based" & is.na(rf$rate_kg_ha)), ]

	keys <- paste(rf$planting_date, rf$treatment, rf$rep, sep="|")
	sp <- split(rf, keys)
	d1 <- do.call(rbind, lapply(sp, function(x) {
		has_na_n <- any(x$ftype == "UAN" & is.na(x$n_rate_kg_ha))
		data.frame(
			planting_date = x$planting_date[1],
			treatment = x$treatment[1],
			rep = x$rep[1],
			plot_id = x$plot[1],
			fertilizer_type = paste(sort(unique(x$ftype)), collapse="; "),
			N_fertilizer = if (has_na_n) NA_real_ else sum(x$n_rate_kg_ha, na.rm=TRUE),
			P_fertilizer = sum(x$p_rate_kg_ha, na.rm=TRUE),
			K_fertilizer = sum(x$k_rate_kg_ha, na.rm=TRUE)
		)
	}))
	rownames(d1) <- NULL

	# 3. Wheat straw yield (moisture basis unstated -> y_residue)
	d3 <- data.frame(
		planting_date = as.character(r3$year),
		treatment = trimws(r3$treatment),
		rep = as.integer(substr(r3$replicate, 2, 2)),
		crop = "wheat",
		y_residue = as.numeric(r3$yield_kg_ha)
	)

	# 4. Plant tissue P concentration (% -> mg/g)
	frac4 <- trimws(r4$fraction)
	# Row 345 (2018 biologically based Soybean R5, 0.04% P) is stover mislabelled as grain
	frac4[r4$year == 2018 & r4$treatment == "biologically based" & r4$replicate == "R5" & r4$P.... == 0.04] <- "stover"
	crop4 <- trimws(gsub("corn", "maize", tolower(r4$Crop)))
	d4g <- data.frame(
		planting_date = as.character(r4$year),
		treatment = trimws(r4$treatment),
		crop = crop4,
		rep = as.integer(substr(r4$replicate, 2, 2)),
		grain_P = as.numeric(r4$P....) * 10
	)[frac4 == "grain", ]
	d4s <- data.frame(
		planting_date = as.character(r4$year),
		treatment = trimws(r4$treatment),
		crop = crop4,
		rep = as.integer(substr(r4$replicate, 2, 2)),
		residue_P = as.numeric(r4$P....) * 10
	)[frac4 == "stover", ]
	d4 <- merge(d4g, d4s, by=c("planting_date", "treatment", "crop", "rep"), all=TRUE)

	# 5. Soil test P (0-25 cm, Bray I; column says mg/g but values 10-85 are mg/kg)
	d7 <- data.frame(
		planting_date = substr(as.Date(r7$Sample_Date, "%m/%d/%Y"), 1, 4),
		treatment = trimws(r7$Treatment),
		crop = trimws(r7$crop),
		rep = as.integer(substr(r7$Replicate, 2, 2)),
		depth_top = 0,
		depth_bottom = 25,
		soil_P = as.numeric(r7$phosphorus_milligramsPerGram)
	)

	d <- merge(d2, d1, by=c("planting_date", "treatment", "rep"), all.x=TRUE)
	d <- merge(d, d3, by=c("planting_date", "treatment", "crop", "rep"), all.x=TRUE)
	d <- merge(d, d4, by=c("planting_date", "treatment", "crop", "rep"), all.x=TRUE)
	d <- merge(d, d7, by=c("planting_date", "treatment", "crop", "rep"), all.x=TRUE)

	# Unfertilized plot-years (biologically based and unfertilized crop years) receive 0 fertilizer
	unfert <- is.na(d$fertilizer_type)
	d$fertilizer_type[unfert] <- "none"
	d$N_fertilizer[unfert] <- 0
	d$P_fertilizer[unfert] <- 0
	d$K_fertilizer[unfert] <- 0

	# Construct plot_id consistently for all 240 rows (T1..T4 + R1..R5)
	tcode <- c(conventional="T1", "no-till"="T2", "reduced input"="T3", "biologically based"="T4")
	d$plot_id <- paste0(unname(tcode[d$treatment]), "R", d$rep)

	# Per KBS LTER MCSE protocol: T1, T3, T4 are conventionally tilled; T2 is no-till
	d$land_prep_method <- ifelse(d$treatment == "no-till", "none", "conventional")
	d$crop_rotation <- "maize;soybean;wheat"
	d$trial_id <- paste0("KBS_", d$planting_date)
	d$country <- "United States"
	d$adm1 <- "Michigan"
	d$location <- "Kellogg Biological Station"
	d$longitude <- -85.3749
	d$latitude <- 42.3956
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	soilmeta <- data.frame(variable = "soil_P", method = "Bray1")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}


