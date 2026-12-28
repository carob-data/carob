# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Africa RISING - A Two Year Cereal Legume in Northern Ghana

This study contains data from different cereal legume rotation systems in northern Ghana.

This project compares different cereal legume rotation systems and determines farmers' preferences.
"

issues <- "
	File 001 (Malawi): the first form has '3 rows x 5 m = 3.75 m2'. With ridges at 0.75 m that is 11.25 m2, which is used here.
	With 3.75 m2 the maize yields would be up to 32 t/ha and the soybean yields up to 20 t/ha; now 10.6 and 6.6 t/ha.
	File 001 does not have the season of each form (the file name says 2013 to 2015); there is no planting date.
	File 001: cowpea on forms 7 and 8 has 3.7 to 6.1 t/ha; perhaps from the whole plot, as on form 12.
	File 001, maize with compost: it is not clear if it also received fertilizer.
	File 002: cowpea yields of 2014 (3.0 and 4.8 t/ha) are from 1 m2 and seem high; those of 2015 are 0.1 to 0.2 t/ha.
	File 002: the second community is Goriyiri in 2014 and 'GUO' in 2015; it should be the same field if this is a rotation.
	File 003: the plant counts of cowpea and groundnut in Bonia and Gia are the same.
"

notes <- "
	File 001 is from Malawi (rotation trials; forms 1 to 15 have the full set of treatments, 16 to 30 a subset). Files 002 to 005 are from Ghana.
	Fertilizer in Malawi (forms 1 to 15) from the protocol of the same trials in doi:10.7910/DVN/BUPNF4.
	Forms 6-8 and 24-27 have a second weighing (dry, and with the groundnuts), which is used.
	Form 7: grain and stover of groundnut were switched for three plots.
	Removed: form 5, an exact copy of form 1 (30 plots); three groundnut plots of form 28 that are repeated in the next replicate.
	Removed: soybean and cowpea of form 12 that were harvested from the whole plot, of unknown size (9 yields, see the comment on the form).
	Grain moisture is given for one plot, or as a mean, on forms 1-4, 9 and 10. It is used for all plots on the form.
	File 002: crop_rotation is from the crops on the same treatment code in 2014 and 2015.
	Strip crops: one record per crop. The yield is per ha of that crop, not of the whole plot.
	File 005: yields and stover were computed from kg per plot (7.5 m2 maize, 4 m2 legumes).
	File 005: maize stover in Goli in 2014 (0.07 to 0.5 kg per plot) removed; it is about ten times too low.
	File 003: the header has Northern Region; the districts are in the Upper East. Plant counts of strip crops in Samboligo are shifted; removed.
	Coordinates are approximate.
	MISSING: fertilizer in Ghana and on forms 16 to 30, varieties (except file 002), planting and harvest dates.
	NOT PROCESSED: sheets for SAS (means of the same data), cob and pod weights, land equivalent ratio (wrong for some plots).
"

	uri <- "doi:10.7910/dvn/ycmmvk"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "IITA;GMOFA",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;crop_rotation;intercrop_fraction;N_fertilizer;P_fertilizer;OM_used",
		response_vars = "yield;y_residue",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "001_legumeMaizeSequentingYieldData2013_2015.xls"]
	f2 <- ff[basename(ff) == "002_maizeLegumeRotation2014-2015.xls"]
	f3 <- ff[basename(ff) == "003_maizeLegumeStrip14.xls"]
	f4 <- ff[basename(ff) == "004_maizeLegumestrip_NR.xls"]
	f5 <- ff[basename(ff) == "005_sasStrip_2014_2015UW.xls"]

	nas <- c("", ".", "*")
	r1 <- carobiner::read.excel(f1, sheet="Sheet1", col_names=FALSE, col_types="text")
	r2a <- carobiner::read.excel(f2, sheet="RAW 2014", na=nas)
	r2b <- carobiner::read.excel(f2, sheet="RAW 2015", na=nas)
	r3 <- carobiner::read.excel(f3, sheet="Raw Data", na=nas)
	r4a <- carobiner::read.excel(f4, sheet="RAW 2014", na=nas)
	r4b <- carobiner::read.excel(f4, sheet="RAW 2015", na=nas)
	r5a <- carobiner::read.excel(f5, sheet="Raw 2014", na=nas)
	r5b <- carobiner::read.excel(f5, sheet="Raw 2015", na=nas)

### Malawi, file 001: one form per farmer, below each other

	i <- grep("HOSTING FARMER", r1[[3]])
	d1form <- data.frame(
		form = as.integer(gsub("\\D", "", r1[[3]][i])),
		location = carobiner::fix_name(gsub("EPA *: *", "", r1[[3]][i-1]), "title")
	)
	form <- cumsum(seq_len(nrow(r1)) %in% i)
	plots <- grepl("^[1-4]", r1[[1]]) & grepl("^[0-9]", r1[[2]])

	# the second weighing is to the right of the first
	left <- which(plots & !(form %in% c(6:8, 24:27)))
	right1 <- which(plots & form %in% 6:8)
	right2 <- which(plots & form %in% 24:27)
	nms <- c("rep", "plot", "treatment", "crop1", "w1", "s1", "m1", "crop2", "w2", "s2")
	d1a <- rbind(
		data.frame(form=form[left], setNames(r1[left, 1:10], nms)),
		data.frame(form=form[right1], setNames(r1[right1, 13:22], nms)),
		data.frame(form=form[right2], setNames(r1[right2, 12:21], nms))
	)

	# from the columns or the comments on the forms
	moist <- data.frame(
		form = c(1, 2, 3, 4, 4, 4, 9, 10),
		crop = c("maize", "maize", "maize", "maize", "groundnut", "soybean", "maize", "maize"),
		yield_moisture = c(21.3, 18, 18, 18.2, 6.9, 12.1, 13.7, 13.2)
	)

	# many cells have non-breaking spaces
	d1a[] <- lapply(d1a, \(x) if (is.character(x)) trimws(gsub("[[:space:]\u00a0]+", " ", x)) else x)
	trt <- tolower(d1a$treatment)
	# legumes in the treatment
	leg <- paste0(ifelse(grepl("pp|pigeon", trt), "pigeon pea_", ""), ifelse(grepl("g/n|gn", trt), "groundnut_", ""),
		ifelse(grepl("soya", trt), "soybean_", ""), ifelse(grepl("cowpea|cp", trt), "cowpea_", ""), ifelse(grepl("beans", trt), "common bean_", ""))
	leg <- gsub("_$", "", leg)
	d1a$with_maize <- grepl("mz|maize", trt)
	d1a$legumes <- leg

	d1b <- data.frame(rbind(d1a, d1a)[c("form", "rep", "plot", "treatment", "with_maize", "legumes")],
		crop = c(d1a$crop1, d1a$crop2), kg = as.numeric(c(d1a$w1, d1a$w2)), stover = as.numeric(c(d1a$s1, d1a$s2)),
		first = rep(c(TRUE, FALSE), each=nrow(d1a))
	)
	d1b <- d1b[!is.na(d1b$kg), ]
	d1b$half <- grepl("half", d1b$crop)
	crop <- tolower(d1b$crop)
	d1b$crop <- ifelse(grepl("^m", crop), "maize", ifelse(grepl("^g", crop), "groundnut", ifelse(grepl("^s", crop), "soybean",
		ifelse(grepl("^c", crop), "cowpea", ifelse(grepl("^b", crop), "common bean", "pigeon pea")))))

	# grain and stover of groundnut are switched for three plots (e.g. 5.9 and 0.61 kg)
	i <- which(d1b$form == 7 & d1b$crop == "groundnut" & d1b$kg > d1b$stover)
	d1b[i, c("kg", "stover")] <- d1b[i, c("stover", "kg")]

	d1b <- d1b[d1b$form != 5, ]
	d1b <- d1b[!(d1b$form == 12 & (d1b$crop == "cowpea" | (d1b$crop == "soybean" & d1b$rep %in% c("1", "2") & d1b$plot == "5") |
		(d1b$crop == "soybean" & d1b$rep == "1" & d1b$plot == "9"))), ]
	d1b <- d1b[!(d1b$form == 28 & d1b$rep == "2" & d1b$plot %in% c("1", "4", "5")), ]

	# maize after legumes, or legumes before maize
	rotated <- !d1b$with_maize
	# legumes that grow together with this crop
	other <- mapply(\(x, y) paste(setdiff(strsplit(x, "_")[[1]], y), collapse=";"), d1b$legumes, d1b$crop)
	other[rotated & d1b$crop == "maize"] <- ""
	other[d1b$with_maize & d1b$crop != "maize"] <- "maize"

	mother <- d1b$form <= 15
	mztrt <- d1b$with_maize & d1b$legumes == ""
	d1 <- data.frame(
		country = "Malawi",
		form = d1b$form,
		rep = as.integer(d1b$rep),
		plot = d1b$plot,
		treatment = d1b$treatment,
		crop = d1b$crop,
		intercrops = ifelse(other == "", "none", other),
		crop_rotation = ifelse(rotated & mother, paste0(d1b$legumes, ";maize"), NA),
		yield = d1b$kg / 11.25 * 10000,
		y_residue = d1b$stover / 11.25 * 10000,
		plot_area = 11.25,
		row_spacing = 75,
		OM_used = grepl("comp", d1b$treatment),
		OM_type = ifelse(grepl("comp", d1b$treatment), "compost", "none"),
		N_fertilizer = NA,
		P_fertilizer = NA
	)
	# rates: maize 69 N and 21 P2O5; maize with or after legumes: half; legumes before maize 12 N and 4 P2O5
	half <- mother & d1$crop == "maize" & !mztrt
	full <- mother & grepl("NPK", d1$treatment)
	legume <- mother & rotated & d1$crop != "maize"
	d1$N_fertilizer[half] <- 34.5
	d1$P_fertilizer[half] <- 10.5 / 2.29
	d1$N_fertilizer[full] <- 69
	d1$P_fertilizer[full] <- 21 / 2.29
	d1$N_fertilizer[legume] <- 12
	d1$P_fertilizer[legume] <- 4 / 2.29
	control <- grepl("control", d1$treatment, ignore.case=TRUE)
	d1[control, c("N_fertilizer", "P_fertilizer")] <- 0
	d1$K_fertilizer <- ifelse(is.na(d1$N_fertilizer), NA, 0)

	d1 <- merge(d1, d1form, by="form", all.x=TRUE)
	d1 <- merge(d1, moist, by=c("form", "crop"), all.x=TRUE)
	d1$trial_id <- paste0("Malawi_", d1$form)
	d1$plot_id <- paste(d1$trial_id, d1$rep, d1$plot, sep="_")
	d1$form <- d1$plot <- NULL

### Ghana

	# get the variables of one crop; v has the column names in r. Plots without this crop are left out
	get_crop <- function(r, crop, id, v) {
		d <- data.frame(crop=crop, id, setNames(r[v], names(v)))
		d[!is.na(d$yield), ]
	}

	# file 002, rotation. The per ha values of 2014 are in the columns without a name
	id2a <- data.frame(year="2014", location=c("Goriyiri", "Pase")[r2a$CMMTY], code=r2a$CODE)
	d2a <- carobiner::bindr(
		get_crop(r2a, "maize", id2a, c(yield="...42", y_residue="...34", y_total="MTBMSS", plant_height="MPLNTH", plant_density="...18", maturity_days="MDTMT")),
		get_crop(r2a, "groundnut", id2a, c(yield="...44", y_residue="...36", y_total="GTBMSS", plant_height="GPLNTH", plant_density="...20", maturity_days="GDTMT")),
		get_crop(r2a, "cowpea", id2a, c(yield="...46", y_residue="...38", y_total="CTBMSS", plant_height="CPLNTH", plant_density="...22", maturity_days="CDTMT")),
		get_crop(r2a, "soybean", id2a, c(yield="...48", y_residue="...40", y_total="SBTBMSS", plant_height="SBPLNTH", plant_density="...24", maturity_days="SBDTMT"))
	)
	d2a <- d2a[d2a$yield > 0, ]

	id2b <- data.frame(year="2015", location=rep(c("Pase", "Guo"), each=8), code=r2b$CODE)
	d2b <- carobiner::bindr(
		get_crop(r2b, "maize", id2b, c(yield="MGYD", y_residue="MSTOVER", plant_density="MNPLTHV", plant_height="MPLNTH")),
		get_crop(r2b, "groundnut", id2b, c(yield="GNGYD", y_residue="GSTOVER", plant_density="GNPLTHV", plant_height="GPLNTH")),
		get_crop(r2b, "cowpea", id2b, c(yield="CGYD", y_residue="CSTOVER", plant_density="CPNPLTHV")),
		get_crop(r2b, "soybean", id2b, c(yield="SBGYD", y_residue="SBSTOVER", plant_density="SBNPLTHV"))
	)
	# per plot of 6.75 m2 to per ha
	d2b[c("yield", "y_residue", "plant_density")] <- d2b[c("yield", "y_residue", "plant_density")] / 6.75 * 10000

	d2 <- carobiner::bindr(d2a, d2b)
	d2$adm1 <- "Upper West"
	d2$treatment <- paste("rotation", d2$code)
	d2$crop_rotation <- c("maize;groundnut", "maize", "maize;cowpea", "maize;soybean", "groundnut;maize", "maize", "cowpea;maize", "soybean;maize")[d2$code]
	d2$variety <- c(maize="Omankwa", groundnut="CRI Azivivi", cowpea="Songotra", soybean="Jenguma")[d2$crop]
	d2$intercrops <- "none"
	d2$trial_id <- paste("rotation", d2$location, d2$year, sep="_")

	# file 003, strip crops
	id3 <- data.frame(year="2014", location=c("Bonia", "Gia", "Tekuru", "Samboligo")[r3$REP],
			adm1="Upper East", adm2=c("Kassena Nankana", "Bongo")[r3$DSTRT], code=r3$TRT)
	d3 <- rbind(
		get_crop(r3, "maize", id3, c(yield="MGYD /ha", y_residue="MSTOVER /ha", plant_height="MPHTASS (cm)", plant_density="MNPLHV")),
		get_crop(r3, "cowpea", id3, c(yield="CGYD /ha", y_residue="CSTOVER /ha", plant_height="CPHTASS (cm)", plant_density="CNPLHV")),
		get_crop(r3, "groundnut", id3, c(yield="GGYD /ha", y_residue="GSTOVER ha", plant_height="GPHTASS (cm)", plant_density="GNPLHV"))
	)
	d3$plant_density <- d3$plant_density / 7.5 * 10000
	d3$plant_density[d3$location == "Samboligo" & d3$code > 3] <- NA

	# file 004, strip crops
	comm4 <- c("Cheyohi", "Tingoli", "Tibogunayili", "Jana", "Duko")
	id4a <- data.frame(year="2014", location=comm4[r4a$CMMTY], code=r4a$TRTMENT)
	d4a <- carobiner::bindr(
		get_crop(r4a, "maize", id4a, c(yield="MGYD...24", y_residue="MSTOVER...30", plant_height="MPHTASS", plant_density="MNPLHV...18", tassling_days="MDFF")),
		get_crop(r4a, "cowpea", id4a, c(yield="CGYD...26", y_residue="CSTOVER...32", plant_height="CPHTASS", plant_density="CNPLHV...20", flowering_days="CDFF")),
		get_crop(r4a, "groundnut", id4a, c(yield="GGYD...28", y_residue="GSTOVER...34", plant_height="GPHTASS", plant_density="GNPLHV...22", flowering_days="GDFF"))
	)
	id4b <- data.frame(year="2015", location=comm4[r4b$rep], code=r4b$trt)
	d4b <- rbind(
		get_crop(r4b, "maize", id4b, c(yield="MGYD...22", y_residue="MSTOVER...16", plant_density="MNPLHV")),
		get_crop(r4b, "cowpea", id4b, c(yield="CGYD...24", y_residue="CSTOVER...18", plant_density="CNPLHV")),
		get_crop(r4b, "groundnut", id4b, c(yield="GGYD...26", y_residue="GSTOVER...20", plant_density="GNPLHV"))
	)
	d4b$plant_density <- d4b$plant_density / 7.5 * 10000
	d4 <- carobiner::bindr(d4a, d4b)
	d4$adm1 <- "Northern"
	d4$adm2 <- ifelse(d4$location %in% c("Jana", "Duko"), "Savelugu", "Tolon")

	# file 005, strip crops. The numbers per plot of 2014 are in the columns without a name
	comm5 <- c("Siriyiri", "Pase", "Goriyiri", "Goli")
	id5a <- data.frame(year="2014", location=comm5[r5a$COMM], code=r5a$TRT)
	d5a <- carobiner::bindr(
		get_crop(r5a, "maize", id5a, c(yield="MYD...40", y_residue="...33", plant_height="MPLTH", plant_density="...17", cob_density="NCOBS", tassling_days="MDTASS")),
		get_crop(r5a, "cowpea", id5a, c(yield="CYD", y_residue="...35", plant_height="CPLHT", plant_density="...19", flowering_days="CDTASS")),
		get_crop(r5a, "groundnut", id5a, c(yield="GYD", y_residue="...37", plant_height="GPLTH", plant_density="...21", flowering_days="GDTASS"))
	)
	d5a$y_residue[d5a$location == "Goli" & d5a$crop == "maize"] <- NA
	id5b <- data.frame(year="2015", location=comm5[r5b$CMMTY], code=r5b[["TRT CODE"]])
	d5b <- carobiner::bindr(
		get_crop(r5b, "maize", id5b, c(yield="MGYD", y_residue="MSTOVER", plant_height="MPLTH", plant_density="MNPLHV", cob_density="MNCOBS")),
		get_crop(r5b, "cowpea", id5b, c(yield="CGYD", y_residue="C STOVER", plant_density="CNPLHV")),
		get_crop(r5b, "groundnut", id5b, c(yield="GGYD", y_residue="GSTOVER", plant_height="GPLTH", plant_density="GNPLHV"))
	)
	d5 <- carobiner::bindr(d5a, d5b)
	d5$plot_area <- ifelse(d5$crop == "maize", 7.5, 4)
	v <- c("yield", "y_residue", "plant_density", "cob_density")
	d5[v] <- d5[v] / d5$plot_area * 10000
	d5$adm1 <- "Upper West"
	d5$adm2 <- ifelse(d5$location %in% c("Siriyiri", "Pase"), "Wa West", "Nadowli")

	ds <- carobiner::bindr(d3, d4, d5)
	ds$treatment <- c("sole maize", "sole cowpea", "sole groundnut", "2 maize : 2 cowpea", "2 maize : 2 groundnut",
			"2 maize : 4 cowpea", "2 maize : 4 groundnut")[ds$code]
	ds$intercrops <- ifelse(ds$code < 4, "none", ifelse(ds$crop != "maize", "maize", ifelse(ds$code %in% c(4, 6), "cowpea", "groundnut")))
	ds$intercrop_type <- ifelse(ds$code < 4, "none", "strip")
	ds$intercrop_fraction <- c(1, 1, 1, 1/2, 1/2, 1/3, 1/3)[ds$code]
	i <- ds$code > 3 & ds$crop != "maize"
	ds$intercrop_fraction[i] <- 1 - ds$intercrop_fraction[i]
	ds$trial_id <- paste("strip", ds$location, ds$year, sep="_")

	d25 <- carobiner::bindr(d2, ds)
	d25$country <- "Ghana"
	d25$planting_date <- d25$year
	d25$plot_id <- paste(d25$trial_id, d25$code, sep="_")
	d25$year <- d25$code <- NULL

	d <- carobiner::bindr(d1, d25)

	# Malawi, except Nsipe: from the paper in doi:10.7910/DVN/BUPNF4
	geo <- data.frame(
		location = c("Goriyiri", "Pase", "Guo", "Siriyiri", "Goli", "Bonia", "Gia", "Tekuru", "Samboligo",
			"Cheyohi", "Tingoli", "Tibogunayili", "Jana", "Duko", "Kandeu", "Linthipe", "Golomoti", "Nsipe"),
		mwadm1 = c(rep(NA, 14), "Ntcheu", "Dedza", "Dedza", "Ntcheu"),
		latitude = c(10.354, 10.029, 10.175, 9.967, 10.365, 10.880, 10.878, 10.865, 10.975, 9.442, 9.383, 9.423, 9.558, 9.566,
			-14.64, -14.20, -14.43, -14.883),
		longitude = c(-2.695, -2.742, -2.755, -2.683, -2.642, -1.117, -1.132, -1.158, -0.838, -1.028, -1.011, -1.032, -0.785, -0.824,
			34.60, 34.10, 34.59, 34.733),
		geo_uncertainty = c(5000, 5000, 10000, rep(5000, 15))
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	i <- d$country == "Malawi"
	d$adm1[i] <- d$mwadm1[i]
	d$mwadm1 <- NULL
	d$geo_from_source <- FALSE

	d$intercropped <- d$intercrops != "none"
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
