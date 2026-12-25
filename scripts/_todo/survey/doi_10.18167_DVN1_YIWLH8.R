# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cropping_system: management system of the field ("agroforestry" or "conventional")
# pair: name of the pair of neighbouring fields (one agroforestry, one conventional)
# litter_twigs, litter_cover_crop, litter_tree_leaves, litter_banana_leaves: dry mass of
#   that litter fraction in the litter quadrat (g/sample)
# canopy_openness: mean openness of the canopy on three hemispherical photographs (%)
# soil_void_ratio: volume of voids / volume of solids
# soil_microporosity: soil microporosity (%)
# soil_macroporosity: soil macroporosity (%)
# soil_CN_ratio: soil C:N ratio
# soil_infiltrability: infiltration rate at the soil surface (mm/h)
# trap_method: macroinvertebrate sampling method
# fauna_group: broad group ("Macro-arthropods" or "Earthworms")
# fauna_class, fauna_order, fauna_family, fauna_species: taxonomic identification
# fauna_abundance: number of individuals in the sample
# diversity_used: status of the record in the diversity analysis of the authors
#   ("yes", "no" or "larvae kept")
# fauna_body_area: body area of the individual, measured on a scan with ImageJ (mm2)
# fauna_body_perimeter: body perimeter of the individual (mm)
# fauna_body_length: longest caliper diameter of the individual (mm)
# fauna_body_width: shortest caliper diameter of the individual (mm)
# fauna_pigmentation: mean grey value of the individual on the scan (0-255)
# fauna_functional_group: trophic group of the individual
# fauna_fragment: is the measured individual a fragment of an earthworm?
# fauna_head: does the measured earthworm have a head?
# several_individuals: does the measurement cover several individuals?
# litter_category: litter fraction of the measured particle
# litter_particle_area: area of the litter particle (mm2)
# litter_particle_perimeter: perimeter of the litter particle (mm)
# litter_particle_length: longest caliper diameter of the litter particle (mm)
# litter_particle_width: shortest caliper diameter of the litter particle (mm)
# litter_pigmentation: mean grey value of the litter particle on the scan (0-255)

carob_script <- function(path) {

"
Abundance, Biomass, and Functional Traits of Macroinvertebrates and Environmental Parameters in Banana Agroecosystems: A Dataset Comparing Agroforestry and Conventional Systems

This dataset includes values for abundance, biomass, and functional traits of macroinvertebrates (arthropods and earthworms), as well as data on soil physicochemical properties, canopy cover and litter traits. A total of 144 samples were collected from the soil of 6 banana fields (3 conventional and 3 agroforestry) in Martinique. Three sampling campaigns were conducted over three consecutive years (2019, 2020, and 2021). Eight independent sampling points were defined per plot for each of which two distinct methods were used: (i) the litter quadrat followed by Tullgren extraction of macroarthropods and (ii) the soil quadrat followed by manual sorting of soil to collect earthworms until 30 cm depth. The individuals were identified to the most precise taxonomic level possible. Soil physico-chemical properties and vegetation cover were measured only during the last campaign.
"

issues <- "
	The six fields are not georeferenced; the centre of the bounding box of the dataset
	is used (9 km). The author should give the coordinates of the three pairs.
	The campaigns are coded 2, 3 and 4 and are taken to be 2019, 2020 and 2021, the
	three years of collection; the files do not say which is which.
	The size of the litter and soil quadrats is not given, so the number of individuals
	and the litter masses cannot be expressed per unit area.
	diversity.csv has no sampling point (replicate), so its rows are linked to the field
	and the campaign (plot_id and date) and not to a record of d.
	The 43 earthworms of sample 2V-EYM-BOB-01 are measured in pixels and not in mm
	(their perimeter is smaller than their length); their measurements are set to NA.
	The trapping method differs between campaigns (litter quadrat in 2019, soil quadrat
	and spade test in 2020, spade test in 2021), which confounds year and method.
"

notes <- "
	Missing: yield, yield_moisture, yield_part, planting_date, harvest_date, plot_area.
	Three pairs of neighbouring banana fields in Martinique, each pair with one
	agroforestry and one conventional field of the same age, practices and soil type
	(Coulis et al., 5th World Agroforestry Congress 2022, poster A21); 8 sampling points
	per field and campaign. The dataset has no associated article.
	d = one record per sampling point and campaign (144), with the litter fractions and
	the canopy openness. long = soil properties per depth (96), the species level counts
	of macroinvertebrates (3004), the ImageJ measurements of the 32696 arthropod and
	2818 earthworm individuals, and of the 692 litter particles.
	The rows that come from diversity.csv have no record_id, which is what write_files
	reports as 'NA detected: record_id'.
	Records are linked to the files by campaign, field and sampling point, because the
	sample codes are not written in the same way in every file. The Rep column of
	arthropods_imagej.csv numbers the individuals and not the sampling point in the
	2021 campaign of EYM-BOH, so the sample code is used there.
	EauCC is the percentage of the field capacity that is filled (soil_WHC_sat), not the
	field capacity itself. Soil N (%) is converted to mg/kg.
	Infiltrability is only measured on the 0-10 cm layer. It is kept in mm/h as
	soil_infiltrability: it is not a saturated hydraulic conductivity, and 270-2521 mm/h
	is far above the range of soil_Ksat.
	The species names of diversity.csv keep the authority and the French notes that
	distinguish the morphospecies of a genus or a family.
	Rows of the ImageJ files that are not an organism (Organism = n) are the grey scale
	calibration patches and waste; they are dropped, as are the 19 'Waste' particles of
	traits_litter.csv. Arthropods are identified by trophic group, except for some that
	are named by order, family or class instead.
	Not processed: the position, shape and pixel intensity columns of the ImageJ files
	(X, Y, XM, YM, BX, BY, Width, Height, Angle, Circ., IntDen, Median, Skew, Kurt,
	Slice, FeretX, FeretY, FeretAngle, AR, Round, Solidity, Mode, Min, Max, StdDev);
	Macro_Micro (ratio of two variables that are kept); the three canopy photographs
	(small row, row and inter-row), which are averaged.
"

	uri <- "doi:10.18167/DVN1/YIWLH8"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "fauna_abundance;fauna_body_area;canopy_openness;soil_pH;soil_C_total;soil_bd",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "composition_litter.csv"]
	f2 <- ff[basename(ff) == "canopee_opening.csv"]
	f3 <- ff[basename(ff) == "soil_properties.csv"]
	f4 <- ff[basename(ff) == "diversity.csv"]
	f5 <- ff[basename(ff) == "arthropods_imagej.csv"]
	f6 <- ff[basename(ff) == "earthworms_imagej.csv"]
	f7 <- ff[basename(ff) == "traits_litter.csv"]

	## mass of each litter fraction, per sampling point
	r1 <- read.csv2(f1, na.strings=c("NA", ""), fileEncoding="CP850")
	## pixel counts of three hemispherical canopy photographs, per sampling point
	r2 <- read.csv2(f2, na.strings=c("NA", ""), fileEncoding="CP850")
	## soil physical and chemical properties, per sampling point and depth
	r3 <- read.csv2(f3, na.strings=c("NA", ""), fileEncoding="CP850")
	## number of individuals per species, per field and campaign
	r4 <- read.csv2(f4, na.strings=c("NA", ""), fileEncoding="CP850")
	## ImageJ measurements of each arthropod
	r5 <- read.csv2(f5, na.strings=c("NA", ""), fileEncoding="CP850")
	## ImageJ measurements of each earthworm
	r6 <- read.csv2(f6, na.strings=c("NA", ""), fileEncoding="CP850")
	## ImageJ measurements of each litter particle
	r7 <- read.csv2(f7, na.strings=c("NA", ""), fileEncoding="CP850")

	year <- c("2"="2019", "3"="2020", "4"="2021")
	## campaign, field and sampling point identify a sample in every file
	key1 <- paste(substr(r1$Date, 1, 1), gsub("_", "-", r1$Plot), r1$Replicate, sep="-")

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		sample_id = r1$Code,
		date = unname(year[substr(r1$Date, 1, 1)]),
		crop = "banana",
		plot_id = gsub("_", "-", r1$Plot),
		pair = gsub("_", " ", trimws(r1$Pair)),
		cropping_system = ifelse(grepl("^agro", tolower(r1$System)), "agroforestry", "conventional"),
		rep = r1$Replicate,
		litter_twigs = r1$Category_TW,
		litter_cover_crop = r1$Category_CC,
		litter_tree_leaves = r1$Category_TL,
		litter_banana_leaves = r1$Category_BL
	)
	d$trial_id <- paste(d$plot_id, d$date, sep="_")

	## openness is the share of sky pixels of the photographs of the small row, the row
	## and the inter-row
	open2 <- 100 * cbind(r2$Canopy_Opening_1 / r2$Total_1, r2$Canopy_Opening_2 / r2$Total_2,
		r2$Canopy_Opening_3 / r2$Total_3)
	key2 <- paste(substr(r2$Date, 1, 1), gsub("_", "-", r2$Plot), r2$Replicate, sep="-")
	d$canopy_openness <- rowMeans(open2)[match(key1, key2)]

	d$country <- "Martinique"
	## centre of the geographic bounding box of the dataset metadata
	d$latitude <- 14.837
	d$longitude <- -61.111
	d$geo_uncertainty <- 9000
	d$geo_source <- "centre of the bounding box in the dataset metadata"
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	key3 <- paste(substr(r3$Date, 1, 1), gsub("_", "-", r3$Plot), r3$Replicate, sep="-")
	i3 <- match(key3, key1)
	long_soil <- data.frame(
		record_id = d$record_id[i3],
		trial_id = d$trial_id[i3],
		plot_id = d$plot_id[i3],
		date = d$date[i3],
		soil_sample_date = "2021",
		depth_top = ifelse(r3$Depth == "0-10cm", 0, 10),
		depth_bottom = ifelse(r3$Depth == "0-10cm", 10, 20),
		soil_bd = r3$Dapp,
		soil_GWC = r3$Eaufield / 100,
		soil_WHC_sat = r3$EauCC,
		soil_void_ratio = r3$Iv,
		soil_microporosity = r3$Microporosite,
		soil_macroporosity = r3$Macroporosite,
		soil_stones = r3$Pierrosite,
		soil_pH = r3$pH,
		soil_C_total = r3$C,
		soil_N_total = r3$N * 10000,
		soil_CN_ratio = r3$CN,
		soil_infiltrability = r3$Infiltrability
	)

	## "famille_x" and "ordre_x" mean that the family or the order was not determined
	ordre <- ifelse(grepl("_", r4$nom_ordre), NA, r4$nom_ordre)
	famille <- ifelse(grepl("_", r4$nom_famille), NA, r4$nom_famille)

	## diversity.csv has no sampling point, so it is linked to the field and the campaign
	long_fauna <- data.frame(
		trial_id = paste(gsub("_", "-", r4$Plot), unname(year[substr(r4$Date, 1, 1)]), sep="_"),
		plot_id = gsub("_", "-", r4$Plot),
		date = unname(year[substr(r4$Date, 1, 1)]),
		trap_method = r4$trapping_method,
		fauna_group = r4$taxa,
		fauna_class = carobiner::fix_name(tolower(r4$nom_classe), "title"),
		fauna_order = carobiner::fix_name(tolower(ordre), "title"),
		fauna_family = famille,
		fauna_species = r4$nom_espece,
		fauna_abundance = r4$abundance,
		diversity_used = c(yes="yes", no="no", "garder larve"="larvae kept")[r4$diversity]
	)

	## the sampling point of the arthropods is only correct in the sample code
	key5 <- sub("^([0-9])[QV]-", "\\1-", r5$Code[r5$Organism == "y"])
	i5 <- match(key5, key1)
	a5 <- r5[r5$Organism == "y", ]
	## most arthropods are identified by trophic group; some by order, family or class
	fgr <- c(DETRI="detritivore", PREDA="predator", HERBI="herbivore")
	ord <- c(DIPTERE="Diptera", DIPTER="Diptera", LEPI="Lepidoptera", HYME="Hymenoptera")
	long_arth <- data.frame(
		record_id = d$record_id[i5],
		trial_id = d$trial_id[i5],
		plot_id = d$plot_id[i5],
		date = d$date[i5],
		trap_method = "Quadra litiere",
		fauna_group = "Macro-arthropods",
		fauna_class = ifelse(a5$Functional_group == "GASTE", "Gastropoda", NA),
		fauna_order = unname(ord[a5$Functional_group]),
		fauna_family = ifelse(a5$Functional_group == "APHID", "Aphididae", NA),
		fauna_functional_group = unname(fgr[a5$Functional_group]),
		several_individuals = a5$Several_individuals == "y",
		fauna_body_area = a5$Area,
		fauna_body_perimeter = a5$Perimeter,
		fauna_body_length = a5$Feret,
		fauna_body_width = a5$MinFeret,
		fauna_pigmentation = a5$Pigmentation
	)

	key6 <- paste(substr(r6$Date, 1, 1), gsub("_", "-", r6$Plot), r6$Replicate, sep="-")[r6$Organism == "y"]
	i6 <- match(key6, key1)
	a6 <- r6[r6$Organism == "y", ]
	long_ew <- data.frame(
		record_id = d$record_id[i6],
		trial_id = d$trial_id[i6],
		plot_id = d$plot_id[i6],
		date = d$date[i6],
		trap_method = "test beche",
		fauna_group = "Earthworms",
		fauna_class = "Clitellata",
		fauna_species = ifelse(grepl(" ", a6$species), a6$species, NA),
		fauna_fragment = a6$fragment == "y",
		fauna_head = a6$head == "y",
		fauna_body_area = a6$Area,
		fauna_body_perimeter = a6$Perimeter,
		fauna_body_length = a6$Feret,
		fauna_body_width = a6$MinFeret,
		fauna_pigmentation = a6$Pigmentation
	)
	## this sample was measured in pixels instead of mm
	px <- key6 == "2-EYM-BOB-1"
	long_ew[px, c("fauna_body_area", "fauna_body_perimeter", "fauna_body_length",
		"fauna_body_width")] <- NA

	key7 <- paste(substr(r7$Date, 1, 1), gsub("_", "-", r7$Plot), r7$Replicate, sep="-")[r7$Category != "Waste"]
	i7 <- match(key7, key1)
	a7 <- r7[r7$Category != "Waste", ]
	long_lit <- data.frame(
		record_id = d$record_id[i7],
		trial_id = d$trial_id[i7],
		plot_id = d$plot_id[i7],
		date = d$date[i7],
		litter_category = c(BL="banana leaves", CC="cover crop", TL="tree leaves", TW="twigs")[a7$Category],
		litter_particle_area = a7$Area,
		litter_particle_perimeter = a7$Perimeter,
		litter_particle_length = a7$Feret,
		litter_particle_width = a7$MinFeret,
		litter_pigmentation = a7$Pigmentation
	)

	long <- carobiner::bindr(long_soil, long_fauna, long_arth, long_ew, long_lit)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
