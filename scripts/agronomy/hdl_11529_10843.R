# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# Partial overlap: Sheet 1 (All Maize yields Henderson, 2005-2016 continuous maize, 285 rows) also appears in hdl:11529/10548832; this dataset additionally includes the maize-sunnhemp rotation maize yields, sunnhemp yields, and legume intercrop yields.

carob_script <- function(path) {

"This trial is designed with 1 conventional farmers practice and 4 conservation agriculture (CA) treatments in 5 replications; Plots are subdivided into a continues maize area and a maize/legume (sunnhemp) rotation to investigate the effect of CA practices on soil quality and system productivity. The trial was set in the growing season of 2005 and is still running through to 2017 and beyond. The treatments are as follows:
T1. Conventional mouldboard ploughing (CPM): maize with residue removal, manual seeding and fertilization in the tilled seedbed after ploughing. Plots are subdivided into split plots with continues maize and a maize/sunnhemp rotation
T2. Sub-soiling with a Magoye ripper (RIM): maize with residue retention, manual seeding and fertilization in the ripping line. Plots are subdivided into split plots with continues maize and a maize/sunnhemp rotation
T3. Direct seeding (DSM) with a Fitarelli Jabplanter: maize with residue retention, seeding and fertilization is carried out with the Jabplanter. Plots are subdivided into split plots with continues maize and a maize/sunnhemp rotation
T4. Basin Planting (BAM): maize with residue retention, a manual system were basins (at 15cm x 15cm x 15cm spacing) are dug with hoes during the winter period and manually seeded and fertilized at the onset of rains. Plots are subdivided into split plots with continues maize and a maize/sunnhemp rotation
T5. Magoye ripping (RI-ML): maize with residue retention, intercropped with cowpea (Vigna unguiculata) at seeding of maize. Plots are subdivided into split plots with continues maize/cowpea pea and a maize/cowpea//sunnh emp rotation."

issues <- "
	Sheet 4 (HRS legume intercropping yield, 2014-2016) lacks a Crop column; species (cowpea on continuous maize, pigeon pea or cowpea on rotation) was inferred from matching years/reps in Sheets 1-2.
"

notes <- "
	Processed all 4 sheets: continuous maize (crop_rotation = \"maize\"), maize in maize-sunnhemp rotation, sunnhemp rotation biomass (yield_part = \"aboveground biomass\", dmy_total), and 2014-2016 intercropped legume yields.
	Fixed 2014 swapped plot/Treat columns in Sheet 4 (HRS legume intercropping yield) and set sole-crop intercrops to \"none\".
	Mapped Harvest year/Year to harvest_date (YYYY) and Year - 1 to planting_date (southern Africa summer rainy season).
	Henderson Research Station coordinates assigned from gazetteer (geo_from_source = FALSE); blanket fertilizer (150 kg/ha Compound D + 30 kg N/ha AN top-dressing) and glyphosate from publication.
	MISSING: yield_moisture.
	NOT PROCESSED: Henderson-2005.2016.xlsx (identical duplicate copy of Henderson 2005.2016.xlsx).
	duplicate_of: the 285 records of continuous maize are also in hdl:11529/10548832, that has more sites.
"

	uri <- "hdl:11529/10843"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		related_to = "overlaps:hdl_11529_10548832",
		project = NA,
		publication = "doi:10.2135/cropsci2014.11.0796",
		data_organization = "CIMMYT",
		treatment_vars = "land_prep_method;residue_prevcrop_used;intercrops;crop_rotation",
		response_vars = "yield;dmy_residue;dmy_total",
		data_type = "experiment",
		carob_contributor = "Siyabusa Mkuhlani;Fredy Chimire",
		carob_effort = NA,
		carob_date = "2024-07-20"
	)

	f <- ff[basename(ff) == "Henderson 2005.2016.xlsx"]

	r1 <- carobiner::read.excel(f, sheet = "All Maize yields Henderson")
	r2 <- carobiner::read.excel(f, sheet = "Maize HRS Mz-SH rotation")
	r3 <- carobiner::read.excel(f, sheet = "HRS sunnhemp yield")
	r4 <- carobiner::read.excel(f, sheet = "HRS legume intercropping yield")

	# Sheet 1: continuous maize split-plots
	crop1 <- tolower(trimws(r1$Crop))
	d1 <- data.frame(
		trial_id = paste0(r1$Location, r1[["Harvest year"]]),
		plot_id = paste0("cont_", r1[["Harvest year"]], "_", r1[["Plot no"]]),
		planting_date = as.character(r1[["Harvest year"]] - 1L),
		harvest_date = as.character(r1[["Harvest year"]]),
		country = r1$Country,
		location = r1$Location,
		rep = as.integer(r1$Rep),
		crop = "maize",
		intercrops = ifelse(crop1 == "maize+mucuna", "velvet bean",
			ifelse(crop1 %in% c("maize+pigeonpea", "maize+piegonpea"), "pigeon pea",
				ifelse(crop1 == "maize+cowpea", "cowpea", "none"))),
		crop_rotation = "maize",
		code = r1$Label,
		dmy_residue = as.numeric(r1[["Non-cob Biomass"]]),
		dmy_total = NA_real_,
		yield = as.numeric(r1[["Grainy ield"]]),
		yield_part = "grain"
	)

	# Sheet 2: maize in maize-sunnhemp rotation split-plots
	crop2 <- tolower(trimws(r2$Crop))
	d2 <- data.frame(
		trial_id = paste0(r2$Location, r2[["Harvest year"]]),
		plot_id = paste0("rot_", r2[["Harvest year"]], "_", r2[["Plot No."]]),
		planting_date = as.character(r2[["Harvest year"]] - 1L),
		harvest_date = as.character(r2[["Harvest year"]]),
		country = r2$Country,
		location = r2$Location,
		rep = as.integer(r2$Rep),
		crop = "maize",
		intercrops = ifelse(crop2 == "maize +pp", "pigeon pea",
			ifelse(crop2 == "maize +cp", "cowpea", "none")),
		crop_rotation = "maize;sunn hemp",
		code = r2$Label,
		dmy_residue = as.numeric(r2[["Biomass yield (kg/ha)"]]),
		dmy_total = NA_real_,
		yield = as.numeric(r2[["Grain yield (kg/ha)"]]),
		yield_part = "grain"
	)

	# Sheet 3: sunn hemp biomass in maize-sunnhemp rotation
	d3 <- data.frame(
		trial_id = paste0(r3$Location, r3$Year),
		plot_id = paste0("sh_", r3$Year, "_", r3[["Plot No."]]),
		planting_date = as.character(r3$Year - 1L),
		harvest_date = as.character(r3$Year),
		country = r3$Country,
		location = r3$Location,
		rep = as.integer(r3$Rep),
		crop = "sunn hemp",
		intercrops = "none",
		crop_rotation = "maize;sunn hemp",
		code = r3$Label,
		dmy_residue = NA_real_,
		dmy_total = as.numeric(r3[["Biomass yield (kg/ha)"]]),
		yield = as.numeric(r3[["Biomass yield (kg/ha)"]]),
		yield_part = "aboveground biomass"
	)

	# Sheet 4: intercropped legume yields (2014-2016, treatment 5 = Magoye ripping + legume)
	# In 2014, plot (all 5) and Treat (5, 8, 11, 19, 25) columns are swapped
	plot4 <- ifelse(r4$Year == 2014, r4$Treat, r4$plot)
	is_rot4 <- r4$subtreat == "Rotation"
	# match Rotation split legume species from Sheet 2 (MRMRPR) by harvest year and rep
	r2_leg <- d2[d2$code == "MRMRPR", c("harvest_date", "rep", "intercrops")]
	leg_rot <- r2_leg$intercrops[match(paste(r4$Year, r4$Rep), paste(r2_leg$harvest_date, r2_leg$rep))]
	crop4 <- ifelse(is_rot4, leg_rot, "cowpea")

	d4 <- data.frame(
		trial_id = paste0(r4$Location, r4$Year),
		plot_id = paste0(ifelse(is_rot4, "rot_", "cont_"), r4$Year, "_", plot4),
		planting_date = as.character(r4$Year - 1L),
		harvest_date = as.character(r4$Year),
		country = r4$Country,
		location = r4$Location,
		rep = as.integer(r4$Rep),
		crop = crop4,
		intercrops = "maize",
		crop_rotation = ifelse(is_rot4, "maize;sunn hemp", "maize"),
		code = ifelse(is_rot4, "MRMRPR", "RIML"),
		dmy_residue = as.numeric(r4[["Biomass (kg/ha)"]]),
		dmy_total = NA_real_,
		yield = as.numeric(r4[["Grain (kg/ha)"]]),
		yield_part = "seed"
	)

	d <- rbind(d1, d2, d3, d4)

	d$adm1 <- "Mashonaland Central"
	d$adm2 <- "Mazowe"
	d$longitude <- 30.9869
	d$latitude <- -17.5721
	d$geo_from_source <- FALSE

	d$intercropped <- d$intercrops != "none"
	d$plot_area <- 18

	# Basal dressing 7:14:7 NPK (Compound D) at 150 kg/ha (10.5 N, 9.177 P, 8.715 K kg/ha)
	# plus 30 kg N/ha top dressing split twice (publication)
	d$fertilizer_type <- "D-compound;AN"
	d$N_fertilizer <- 10.5 + 30
	d$P_fertilizer <- 9.177
	d$K_fertilizer <- 8.715
	d$N_splits <- 2L

	d$herbicide_used <- TRUE
	d$herbicide_product <- "glyphosate"

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	d$planting_method <- ifelse(d$code %in% c("DSM", "DSMR", "MDS", "MDSP"), "mechanized", "manual")

	d$land_prep_method <- NA_character_
	d$land_prep_method[d$code %in% c("CP", "CPM", "CPR", "MCP")] <- "conventional"
	d$land_prep_method[d$code %in% c("BAM", "BAMR", "MBA")] <- "basins"
	d$land_prep_method[d$code %in% c("RIM", "RIML", "MRMR", "MRM", "MRMP", "MRMRPR", "MR")] <- "ripping"
	d$land_prep_method[d$code %in% c("DSM", "DSMR", "MDS", "MDSP")] <- "reduced tillage"

	d$residue_prevcrop_used <- !(d$code %in% c("CP", "CPM", "CPR", "MCP"))

	treatcode <- c("CPM", "RIM", "DSM", "BAM", "RIML", "CPR", "MRMR", "DSMR", "BAMR",
		"MRMRPR", "MCP", "MR", "MDS", "MBA", "MDSP", "CP", "MRM", "MRMP")
	treatname <- c(
		"Conventional mouldboard ploughing", "Magoye ripper-maize residue", "Direct seeding-animal drawn seeder",
		"Basin", "Magoye ripper-legume", "Conventional mouldboard ploughing-rotation",
		"Magoye ripper-maize rotation", "Direct seeding-animal drawn seeder rotation", "Basin rotation",
		"Magoye ripper-legume rotation", "Conventional ploughing-rotation", "Magoye ripper-maize rotation",
		"Direct seeding-animal drawn seeder", "Basin", "Direct seeding-animal drawn seeder",
		"Conventional mouldboard ploughing", "Magoye ripper", "Magoye ripper-maize rotation"
	)
	d$treatment <- treatname[match(d$code, treatcode)]
	d$code <- NULL

	d$yield_isfresh <- NA

	# the continuous maize; found by year, treatment, replicate and yield
	d$duplicate_of <- ifelse((d$crop %in% "maize") & (d$crop_rotation %in% "maize"), "hdl_11529_10548832", NA)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
