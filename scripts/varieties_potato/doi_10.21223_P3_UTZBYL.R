# R script for "carob"

carob_script <- function(path) {

"The genotype x environment interaction (GXE) does see the importance of environmental effect on the adaptation and varietal performance. Therefore, breeders must have a methodology for quantifying and interpreting the GXE interaction and thus help clarify areas where a genotype can be useful. New statistical methods allow the identification and recommendation of new clones with specific or broad adaptation. The combination of Geographic Information System (GIS) with an analysis of variance of AMMI models (Additive Main Effects and Multiplicative Interactions), SREG (Sites Regression Model) and PLS (Partial Least Squares Regression) offer a new possibility to predict potential areas for production of these materials. Regional yield trials are networks of experiments by which a set of cultivars is usually assessed to make genotype recommendation."


	uri <- "doi:10.21223/P3/UTZBYL"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		publication = NA,
		data_organization = "CIP",
		carob_contributor = "Cedric Ngakou",
		data_type = "experiment",
		response_vars = "yield_marketable",
		treatment_vars = "variety",
		project = NA,
		carob_effort = NA,
		carob_date = "2023-10-30"
	)

	process <- carobiner::get_function("process_cip_lbvars", path, group)
	ff <- ff[grep("^PTYL200", basename(ff))]

	proc_fun <- function(f) {
		r <- process(f)
		k <- carobiner::read.excel(f, sheet="Soil_analysis")
		k <- k[, c("Abbreviture", "Unit", "Data1", "Data2")]
		vars <- c("pH", "EC", "CaCO3", "MO", "P", "K", "Sand", "Silt", "Clay", "CEC", "ExCa2", "ExMg2", "ExK", "ExNa", "ExAl3_H", "TCA", "TBAS")
		k <- k[k$Abbreviture %in% vars, ]
		k$Data1 <- as.numeric(k$Data1)
		k$Data2 <- as.numeric(k$Data2)
		kk <- as.list(rowMeans(k[, c("Data1", "Data2")], na.rm=TRUE))
		names(kk) <- k$Abbreviture
		r$soil_pH <- kk$pH
		r$soil_EC <- kk$EC
		r$soil_SOM <- kk$MO
		r$soil_P <- kk$P
		r$soil_K <- kk$K
		r$soil_sand <- kk$Sand
		r$soil_clay <- kk$Clay
		r$soil_silt <- kk$Silt
		r$soil_CEC <- kk$CEC
		r$soil_Ca_exch <- kk$ExCa2
		r$soil_Mg_exch <- kk$ExMg2
		r$soil_K_exch <- kk$ExK
		r$soil_Na_exch <- kk$ExNa
		r$soil_ex_acidity <- kk$ExAl3_H
		r
	}

	d <- lapply(ff, proc_fun)
	d <- do.call(carobiner::bindr, d)

	d$on_farm <- TRUE
	d$inoculated <- FALSE
	# total tuber yield (TTWP) is not reported, only marketable tuber yield
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d)
}
