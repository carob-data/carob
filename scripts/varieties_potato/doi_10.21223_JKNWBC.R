# R script for "carob"


carob_script <- function(path) {

"In 2019-2020 season, three clones with high levels of resistance to late blight were evaluated in adaptation and efficiency trials for tuber yield, dry matter content, frying and baking quality throughout Peru in six locations, compared to two varieties planted by farmers and very well accepted by final consumers, Canchan and Unica, these are currently also used for frying in sticks, but without stability in all crops due to the genotype x environment interaction. The randomized complete block design was used with three replications of 150 plants, the fertilization dose was 200-220-180 Kg of NPK, using potassium sulfate as a source of potassium to improve frying quality. At harvest, samples were taken to determine dry matter, reducing sugar content, traditional and blanched frying color, and baking quality. The clone was equal to or superior to the controls for the yield of tubers, it presented good quality of frying color in all localities compared to the control varieties that did not present good quality of frying color in all localities, It is expected to complete all the documents requested by the Peruvian Seed Authority (SENASA) to be registered as a new potato variety with resistance to late blight and quality for frying and / or baking."

issues <- "
	Two yields of CIP395123.6 in PTYield122019_MAJ_exp6 differ from those in doi:10.21223/XPF4C8.
"

notes <- "
	duplicate_of: the trials in Huanuco and Huancayo (18 records) are also in doi:10.21223/EUXW6Y, that has 12 varieties.
	duplicate_of: the trial in Huamachuco (9 records) is also in doi:10.21223/QVAASL, that has 12 varieties.
	duplicate_of: the trials in Majes (18 records) are also in doi:10.21223/XPF4C8, that has 12 varieties.
"


	uri <- "doi:10.21223/JKNWBC"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		related_to = "overlaps:doi_10.21223_EUXW6Y;overlaps:doi_10.21223_QVAASL;overlaps:doi_10.21223_XPF4C8",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		response_vars = "yield;yield_marketable",
		treatment_vars = "variety",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2024-06-16"
	)

	process <- carobiner::get_function("process_cip_lbvars", path, group)

	# Process the 6 individual location fieldbooks (exclude the combined summary file)
	f <- ff[grepl("^PTYield", basename(ff)) & !grepl("Combinado", basename(ff))]
	d <- lapply(f, process)
	d <- do.call(carobiner::bindr, d)

	# PTYield122019_HCO_exp2 has NA Locality; adm2/adm3 is Chinchao
	d$location[is.na(d$location)] <- d$adm3[is.na(d$location)]

	d$on_farm <- TRUE
	d$inoculated <- FALSE
	d$season <- "2019-2020"

	## From data description: 200-220-180 kg/ha NPK
	d$N_fertilizer <- 200
	d$P_fertilizer <- 220 / 2.29
	d$K_fertilizer <- 180 / 1.2051

	# the same plots; found by variety, replicate and yield
	d$duplicate_of <- NA
	d$duplicate_of[d$trial_id %in% c("PTYield122019_HCO_exp2", "PTYield122019_HYO_exp5")] <- "doi_10.21223_EUXW6Y"
	d$duplicate_of[d$trial_id %in% "PTYield122019_HCHO_exp2"] <- "doi_10.21223_QVAASL"
	d$duplicate_of[d$trial_id %in% c("PTYield122019_MAJ_exp3", "PTYield122019_MAJ_exp6")] <- "doi_10.21223_XPF4C8"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
