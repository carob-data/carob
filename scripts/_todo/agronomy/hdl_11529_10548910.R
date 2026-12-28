# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Reduced tillage and crop diversification can improve productivity and  profitability of rice-based rotations of the Eastern Gangetic Plains

Intensive rice (Oryza sativa)-based cropping systems in south Asia provide much of the calorie and protein requirements of low to middle-income rural and urban populations. Intensive tillage practices demand more resources, damage soil quality, and reduce crop yields and profit margins. Crop diversification along with 
conservation agriculture (CA)-based management practices may reduce external input use, improve resource-use 
efficiency, and increase the productivity and profitability of intensive cropping systems. A field study was 
conducted on loamy soil in a sub-tropical climate in northern Bangladesh to evaluate the effects of three tillage 
options and six rice-based cropping sequences on grain, calorie, and protein yields and gross margins (GM) for 
different crops and cropping sequences. The three tillage options were: (1) conservation agriculture (CA) with all 
crops in sequences untilled, (2) alternating tillage (AT) with the monsoon season rice crop tilled but winter 
season crops untilled, and (3) conventional tillage (CT) with all crops in sequences tilled. The six cropping sequences were: rice-rice (R-R), rice-mung bean (Vigna radiata) (R-MB), rice-wheat (Triticum aestivum) (R-W), ricemaize (Zea mays) (R-M), rice-wheat-mung bean (R-W-MB), and rice-maize-mung bean (R-M-MB). Over three 
years of experimentation, the average monsoon rice yield was 8% lower for CA than CT, but the average winter 
crops yield was 13% higher for CA than CT. Systems rice equivalent yield (SREY) and systems calorie and protein 
yields were about 5%, 3% and 6%, respectively, higher under CA than CT; additionally, AT added approximately 
1% more to these benefits. The systems productivity gain under CA and AT resulted in higher GM by 16% while 
reducing the labor and total production cost under CA than CT. The R-M rotation had higher SREY, calorie, 
protein yields, and GM by 24%, 26%, 66%, and 148%, respectively, than the predominantly practiced R-R 
rotation. The R-W-MB rotation had the highest SREY (30%) and second highest (118%) GM. Considering the 
combined effect of tillage and cropping system, CA with R-M rotation showed superior performance in terms of 
SREY, protein yield, and GM. The distribution of labor use and GM across rotations was grouped into four 
categories: R-W in low-low (low labor use and low GM), R-M in low-high (low labor use and high GM), R-W-MB 
and R-M-MB in high-high (high labor use and high GM) and R-R and R-MB in high-low (high labor use and low 
GM). In conclusion, CA performed better than CT in different winter crops and cropping systems but not in 
monsoon rice. Our results demonstrate the multiple benefits of partial and full CA-based tillage practices 
employed with appropriate crop diversification to achieve sustainable food security with greater calorie and 
protein intake while maximizing farm profitability of intensive rice-based rotational systems.
"

issues <- "
	The planting and transplanting dates are the approximate dates in the paper.
"

notes <- "
	The workbook has the rice equivalent, protein and calorie yield of each crop, but not the grain yield.
	The yield was computed from the protein yield with the protein contents in the paper
	(rice 6.6%, wheat 11.2%, maize 9.9%, mung bean 23.7%). The averages are the same as in the paper.
	The mung bean after maize did not set grain (see the paper). These 36 records have a yield of zero.
	The management was taken from the paper. The variety, spacing and seed rate are also in the guidelines in the dataset.
	The sulfur rates in the paper (30, 36 and 110 kg/ha) are for gypsum according to the guidelines.
	The guidelines have 120 kg N/ha for winter rice, the paper has 100 kg N/ha (used here).
	The tillage of winter rice in the alternate treatment is unpuddled, as in the guidelines and the paper.
	MISSING: straw yield, harvest dates, amount of irrigation for each plot, exact planting dates.
	NOT PROCESSED: rice equivalent yield, calories, protein, costs, income and labour, and the averages.
	The yields are not in the other SRFSI datasets (on-farm trials in Rangpur, Rajshahi, India and Nepal).
"

	uri <- "hdl:11529/10548910"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "BARI; CIMMYT; BAU",
		publication = "doi:10.1016/j.fcr.2022.108791",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "split-plot with cropping system as main plot and tillage as subplot, four replicates",
		data_type = "experiment",
		treatment_vars = "land_prep_method;crop_rotation",
		response_vars = "yield",
		carob_completion = 80,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "20201227_Figure-CA Arshadul-Dataverse.xlsx"]
	# there is a table with averages to the right of the plot data (columns 1 to 16)
	r <- carobiner::read.excel(f, sheet="System Yield", .name_repair="minimal")[, 1:16]
	r <- r[!is.na(r$Year), ]

	## one row for each crop in a plot. "protein" is in kg/ha
	plots <- data.frame(
		year = as.integer(r$Year),
		rep = as.integer(r$Rep),
		system = r$CS,
		tillage = r$Tr
	)
	d <- rbind(
		data.frame(plots, season="kharif", protein=as.numeric(r[["Monsoon-Protein"]])),
		data.frame(plots, season="rabi", protein=as.numeric(r[["Winter-Protein"]])),
		data.frame(plots, season="early wet", protein=as.numeric(r[["Summer-Protein"]]))
	)
	# only two of the systems have a third crop
	d <- d[d$season != "early wet" | d$system %in% c("RWMb", "RMMb"), ]

	d$crop <- "rice"
	i <- d$season == "rabi"
	d$crop[i] <- c(RR="rice", RMb="mung bean", RW="wheat", RWMb="wheat", RM="maize", RMMb="maize")[d$system[i]]
	d$crop[d$season == "early wet"] <- "mung bean"
	d$crop_rotation <- c(RR="rice;rice", RMb="rice;mung bean", RW="rice;wheat", RWMb="rice;wheat;mung bean",
			RM="rice;maize", RMMb="rice;maize;mung bean")[d$system]

	## management of the crops: protein content (%), moisture (%), kg/ha of nutrients, gypsum and seed, and spacing (cm)
	crops <- data.frame(
		name = c("short rice", "long rice", "winter rice", "wheat", "maize", "mung bean"),
		variety = c("BINA Dhan-7", "BR 11", "BRRI Dhan-29", "BARI Gom-26", "NK 40", "BARI Mung-6"),
		protein_content = c(6.6, 6.6, 6.6, 11.2, 9.9, 23.7),
		yield_moisture = c(14, 14, 14, 14, 15.5, 12),
		N_fertilizer = c(68, 81, 100, 100, 250, 0),
		P_fertilizer = c(22, 25, 24, 24, 45, 0),
		K_fertilizer = c(25, 30, 50, 50, 130, 0),
		gypsum = c(30, 36, 0, 110, 0, 0),
		seed_rate = c(40, 40, 40, 120, NA, 40),
		row_spacing = c(20, 20, 20, NA, 60, NA),
		plant_spacing = c(20, 20, 20, NA, 20, NA)
	)
	# short duration rice was used in the systems with three crops
	d$name <- d$crop
	i <- d$season == "kharif"
	d$name[i] <- ifelse(d$system[i] %in% c("RWMb", "RMMb"), "short rice", "long rice")
	d$name[d$season == "rabi" & d$crop == "rice"] <- "winter rice"
	d <- merge(d, crops, by="name")

	d$yield <- 100 * d$protein / d$protein_content
	d$yield_isfresh <- TRUE
	d$yield_part <- ifelse(d$crop == "mung bean", "seed", "grain")

	## tillage. CT: conventional for all crops; ALT: only for the monsoon rice; CA: for none of the crops.
	# Conventional rice is puddled. The CA monsoon rice was transplanted without tillage, the other crops were strip tilled.
	d$land_prep_method <- "strip tillage"
	d$land_prep_method[d$tillage == "CT"] <- "conventional"
	d$land_prep_method[d$crop == "rice" & d$tillage == "CT"] <- "puddled"
	d$land_prep_method[d$season == "kharif" & d$tillage == "ALT"] <- "puddled"
	d$land_prep_method[d$season == "kharif" & d$tillage == "CA"] <- "none"
	d$land_prep_method[d$name == "winter rice" & d$tillage != "CT"] <- "not puddled"
	# mung bean was sown between the maize plants 
	d$land_prep_method[d$system == "RMMb" & d$season == "early wet"] <- "none"
	d$treatment <- paste(d$system, d$tillage, sep="-")

	d$planting_method <- ifelse(d$crop == "rice", "transplanting", "line sowing")
	d$planting_method[d$crop == "mung bean" & (d$tillage == "CT" | d$system == "RMMb")] <- "broadcasting"

	## approximate dates. The rabi crops of the cycle that starts with the 2013 monsoon rice are harvested in 2014
	d$transplanting_date <- NA
	d$transplanting_date[d$season == "kharif"] <- paste0(d$year[d$season == "kharif"], "-07-15")
	i <- d$name == "winter rice"
	d$transplanting_date[i] <- paste0(d$year[i] + 1, "-01-15")
	d$planting_date <- as.character(d$year)
	i <- d$crop %in% c("wheat", "maize")
	d$planting_date[i] <- paste0(d$year[i], "-11-15")
	i <- d$crop == "mung bean"
	d$planting_date[i] <- paste0(d$year[i] + 1, c(RMb="-02-15", RWMb="-03-25", RMMb="-04-25")[d$system[i]])

	d$fertilizer_type <- "urea;DAP;TSP;KCl"
	d$fertilizer_type[d$gypsum > 0] <- "urea;DAP;TSP;KCl;gypsum"
	d$fertilizer_type[d$crop == "mung bean"] <- "none"

	## weeds were controlled with herbicides in CA, and with tillage and by hand in the other treatments
	d$herbicide_used <- d$tillage == "CA"
	d$herbicide_product <- ifelse(d$herbicide_used, "glyphosate;pretilachlor", "none")
	d$insecticide_used <- FALSE
	d$fungicide_used <- FALSE
	d$irrigated <- TRUE

	d$country <- "Bangladesh"
	d$adm1 <- "Mymensingh"
	d$adm2 <- "Jamalpur"
	d$location <- "Jamalpur"
	d$site <- "BARI Regional Agricultural Research Station"
	d$latitude <- 24.9419
	d$longitude <- 89.9279
	d$elevation <- 21.6
	d$geo_from_source <- TRUE

	## soil, 0 to 15 cm, before the experiment
	d$soil_texture <- "loam"
	d$soil_sand <- 47.3
	d$soil_silt <- 30
	d$soil_clay <- 22.7
	d$soil_pH <- 6.2
	d$soil_SOM <- 0.77
	d$soil_N_total <- 420
	d$soil_P <- 12.8
	d$soil_K_exch <- 0.05
	d$soil_S <- 10.58
	d$soil_Zn <- 0.80
	d$soil_B <- 0.14
	d$soil_Cu <- 0.98
	d$soil_Fe <- 36
	d$soil_Mn <- 3.7

	d$trial_id <- paste("Jamalpur", d$year, d$season, sep="_")
	d$plot_id <- paste(d$trial_id, d$rep, d$system, d$tillage, sep="_")
	d$plot_area <- 120
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	d[c("name", "year", "system", "tillage", "protein", "protein_content")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
