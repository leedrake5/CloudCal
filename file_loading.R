fileloading <- "loaded"

# Lines


standard <- c("Spectrum", "Ca.K.alpha", "Ti.K.alpha", "Fe.K.alpha")

kalphaLines <- c("Na"="Na.K.alpha",  "Mg"="Mg.K.alpha", "Al"="Al.K.alpha", "Si"="Si.K.alpha", "P"="P.K.alpha", "S"="S.K.alpha", "Cl"="Cl.K.alpha", "Ar"="Ar.K.alpha", "K"="K.K.alpha", "Ca"="Ca.K.alpha", "Sc"="Sc.K.alpha", "Ti"="Ti.K.alpha", "V"="V.K.alpha", "Cr"="Cr.K.alpha", "Mn"="Mn.K.alpha", "Fe"="Fe.K.alpha", "Co"="Co.K.alpha", "Ni"="Ni.K.alpha", "Cu"="Cu.K.alpha", "Zn"="Zn.K.alpha", "Ga"="Ga.K.alpha", "Ge"="Ge.K.alpha", "As"="As.K.alpha", "Se"="Se.K.alpha", "Br"="Br.K.alpha", "Kr"="Kr.K.alpha", "Rb"="Rb.K.alpha", "Sr"="Sr.K.alpha", "Y"="Y.K.alpha", "Zr"="Zr.K.alpha", "Nb"="Nb.K.alpha", "Mo"="Mo.K.alpha", "Ru"="Ru.K.alpha", "Rh"="Rh.K.alpha", "Pd"="Pd.K.alpha", "Ag"="Ag.K.alpha", "Cd"="Cd.K.alpha", "In"="In.K.alpha", "Sn"="Sn.K.alpha", "Sb"="Sb.K.alpha", "Te"="Te.K.alpha", "I"="I.K.alpha", "Xe"="Xe.K.alpha", "Cs"="Cs.K.alpha", "Ba"="Ba.K.alpha", "La"="La.K.alpha", "Ce"="Ce.K.alpha", "Pr"="Pr.K.alpha", "Nd"="Nd.K.alpha", "Pm"="Pm.K.alpha", "Sm"="Sm.K.alpha", "Eu"="Eu.K.alpha", "Gd"="Gd.K.alpha", "Tb"="Tb.K.alpha", "Dy"="Dy.K.alpha", "Ho"="Ho.K.alpha", "Er"="Er.K.alpha", "Tm"="Tm.K.alpha", "Yb"="Yb.K.alpha", "Lu"="Lu.K.alpha", "Hf"="Hf.K.alpha", "Ta"="Ta.K.alpha", "W"="W.K.alpha", "Re"="Re.K.alpha", "Os"="Os.K.alpha", "Ir"="Ir.K.alpha", "Pt"="Pt.K.alpha", "Au"="Au.K.alpha", "Hg"="Hg.K.alpha", "Tl"="Tl.K.alpha", "Pb"="Pb.K.alpha", "Bi"="Bi.K.alpha", "Po"="Po.K.alpha", "At"="At.K.alpha", "Rn"="Rn.K.alpha", "Fr"="Fr.K.alpha", "Ra"="Ra.K.alpha", "Ac"="Ac.K.alpha", "Th"="Th.K.alpha", "Pa"="Pa.K.alpha", "U"="U.K.alpha")

kbetaLines <- c("Na"="Na.K.beta",  "Mg"="Mg.K.beta", "Al"="Al.K.beta", "Si"="Si.K.beta", "P"="P.K.beta", "S"="S.K.beta", "Cl"="Cl.K.beta", "Ar"="Ar.K.beta", "K"="K.K.beta", "Ca"="Ca.K.beta", "Sc"="Sc.K.beta", "Ti"="Ti.K.beta", "V"="V.K.beta", "Cr"="Cr.K.beta", "Mn"="Mn.K.beta", "Fe"="Fe.K.beta", "Co"="Co.K.beta", "Ni"="Ni.K.beta", "Cu"="Cu.K.beta", "Zn"="Zn.K.beta", "Ga"="Ga.K.beta", "Ge"="Ge.K.beta", "As"="As.K.beta", "Se"="Se.K.beta", "Br"="Br.K.beta", "Kr"="Kr.K.beta", "Rb"="Rb.K.beta", "Sr"="Sr.K.beta", "Y"="Y.K.beta", "Zr"="Zr.K.beta", "Nb"="Nb.K.beta", "Mo"="Mo.K.beta", "Ru"="Ru.K.beta", "Rh"="Rh.K.beta", "Pd"="Pd.K.beta", "Ag"="Ag.K.beta", "Cd"="Cd.K.beta", "In"="In.K.beta", "Sn"="Sn.K.beta", "Sb"="Sb.K.beta", "Te"="Te.K.beta", "I"="I.K.beta", "Xe"="Xe.K.beta", "Cs"="Cs.K.beta", "Ba"="Ba.K.beta", "La"="La.K.beta", "Ce"="Ce.K.beta", "Pr"="Pr.K.beta", "Nd"="Nd.K.beta", "Pm"="Pm.K.beta", "Sm"="Sm.K.beta", "Eu"="Eu.K.beta", "Gd"="Gd.K.beta", "Tb"="Tb.K.beta", "Dy"="Dy.K.beta", "Ho"="Ho.K.beta", "Er"="Er.K.beta", "Tm"="Tm.K.beta", "Yb"="Yb.K.beta", "Lu"="Lu.K.beta", "Hf"="Hf.K.beta", "Ta"="Ta.K.beta", "W"="W.K.beta", "Re"="Re.K.beta", "Os"="Os.K.beta", "Ir"="Ir.K.beta", "Pt"="Pt.K.beta", "Au"="Au.K.beta", "Hg"="Hg.K.beta", "Tl"="Tl.K.beta", "Pb"="Pb.K.beta", "Bi"="Bi.K.beta", "Po"="Po.K.beta", "At"="At.K.beta", "Rn"="Rn.K.beta", "Fr"="Fr.K.beta", "Ra"="Ra.K.beta", "Ac"="Ac.K.beta", "Th"="Th.K.beta", "Pa"="Pa.K.beta", "U"="U.K.beta")

lalphaLines <- c("Si"="Si.L.alpha", "P"="P.L.alpha", "S"="S.L.alpha", "Cl"="Cl.L.alpha", "Ar"="Ar.L.alpha", "K"="K.L.alpha", "Ca"="Ca.L.alpha", "Sc"="Sc.L.alpha", "Ti"="Ti.L.alpha", "V"="V.L.alpha", "Cr"="Cr.L.alpha", "Mn"="Mn.L.alpha", "Fe"="Fe.L.alpha", "Co"="Co.L.alpha", "Ni"="Ni.L.alpha", "Cu"="Cu.L.alpha", "Zn"="Zn.L.alpha", "Ga"="Ga.L.alpha", "Ge"="Ge.L.alpha", "As"="As.L.alpha", "Se"="Se.L.alpha", "Br"="Br.L.alpha", "Kr"="Kr.L.alpha", "Rb"="Rb.L.alpha", "Sr"="Sr.L.alpha", "Y"="Y.L.alpha", "Zr"="Zr.L.alpha", "Nb"="Nb.L.alpha", "Mo"="Mo.L.alpha", "Ru"="Ru.L.alpha", "Rh"="Rh.L.alpha", "Pd"="Pd.L.alpha", "Ag"="Ag.L.alpha", "Cd"="Cd.L.alpha", "In"="In.L.alpha", "Sn"="Sn.L.alpha", "Sb"="Sb.L.alpha", "Te"="Te.L.alpha", "I"="I.L.alpha", "Xe"="Xe.L.alpha", "Cs"="Cs.L.alpha", "Ba"="Ba.L.alpha", "La"="La.L.alpha", "Ce"="Ce.L.alpha", "Pr"="Pr.L.alpha", "Nd"="Nd.L.alpha", "Pm"="Pm.L.alpha", "Sm"="Sm.L.alpha", "Eu"="Eu.L.alpha", "Gd"="Gd.L.alpha", "Tb"="Tb.L.alpha", "Dy"="Dy.L.alpha", "Ho"="Ho.L.alpha", "Er"="Er.L.alpha", "Tm"="Tm.L.alpha", "Yb"="Yb.L.alpha", "Lu"="Lu.L.alpha", "Hf"="Hf.L.alpha", "Ta"="Ta.L.alpha", "W"="W.L.alpha", "Re"="Re.L.alpha", "Os"="Os.L.alpha", "Ir"="Ir.L.alpha", "Pt"="Pt.L.alpha", "Au"="Au.L.alpha", "Hg"="Hg.L.alpha", "Tl"="Tl.L.alpha", "Pb"="Pb.L.alpha", "Bi"="Bi.L.alpha", "Po"="Po.L.alpha", "At"="At.L.alpha", "Rn"="Rn.L.alpha", "Fr"="Fr.L.alpha", "Ra"="Ra.L.alpha", "Ac"="Ac.L.alpha", "Th"="Th.L.alpha", "Pa"="Pa.L.alpha", "U"="U.L.alpha")

lbetaLines <- c("Ca"="Ca.L.beta", "Sc"="Sc.L.beta", "Ti"="Ti.L.beta", "V"="V.L.beta", "Cr"="Cr.L.beta", "Mn"="Mn.L.beta", "Fe"="Fe.L.beta", "Co"="Co.L.beta", "Ni"="Ni.L.beta", "Cu"="Cu.L.beta", "Zn"="Zn.L.beta", "Ga"="Ga.L.beta", "Ge"="Ge.L.beta", "As"="As.L.beta", "Se"="Se.L.beta", "Br"="Br.L.beta", "Kr"="Kr.L.beta", "Rb"="Rb.L.beta", "Sr"="Sr.L.beta", "Y"="Y.L.beta", "Zr"="Zr.L.beta", "Nb"="Nb.L.beta", "Mo"="Mo.L.beta", "Ru"="Ru.L.beta", "Rh"="Rh.L.beta", "Pd"="Pd.L.beta", "Ag"="Ag.L.beta", "Cd"="Cd.L.beta", "In"="In.L.beta", "Sn"="Sn.L.beta", "Sb"="Sb.L.beta", "Te"="Te.L.beta", "I"="I.L.beta", "Xe"="Xe.L.beta", "Cs"="Cs.L.beta", "Ba"="Ba.L.beta", "La"="La.L.beta", "Ce"="Ce.L.beta", "Pr"="Pr.L.beta", "Nd"="Nd.L.beta", "Pm"="Pm.L.beta", "Sm"="Sm.L.beta", "Eu"="Eu.L.beta", "Gd"="Gd.L.beta", "Tb"="Tb.L.beta", "Dy"="Dy.L.beta", "Ho"="Ho.L.beta", "Er"="Er.L.beta", "Tm"="Tm.L.beta", "Yb"="Yb.L.beta", "Lu"="Lu.L.beta", "Hf"="Hf.L.beta", "Ta"="Ta.L.beta", "W"="W.L.beta", "Re"="Re.L.beta", "Os"="Os.L.beta", "Ir"="Ir.L.beta", "Pt"="Pt.L.beta", "Au"="Au.L.beta", "Hg"="Hg.L.beta", "Tl"="Tl.L.beta", "Pb"="Pb.L.beta", "Bi"="Bi.L.beta", "Po"="Po.L.beta", "At"="At.L.beta", "Rn"="Rn.L.beta", "Fr"="Fr.L.beta", "Ra"="Ra.L.beta", "Ac"="Ac.L.beta", "Th"="Th.L.beta", "Pa"="Pa.L.beta", "U"="U.L.beta")

mLines <- c("W"="W.M.line", "Re"="Re.M.line", "Os"="Os.M.line", "Ir"="Ir.M.line", "Pt"="Pt.M.line", "Au"="Au.M.line", "Hg"="Hg.M.line", "Tl"="Tl.M.line", "Pb"="Pb.M.line", "Bi"="Bi.M.line", "Th"="Th.M.line", "U"="U.M.line")

spectralLines <- c(paste0(names(kalphaLines), ".K.alpha"), paste0(names(kbetaLines), ".K.beta"), paste0(names(lalphaLines), ".L.alpha"), paste0(names(lbetaLines), ".L.beta"), paste0(names(mLines), ".M.line"))


remove_na <- function(vector){
  return(vector[!is.na(vector)])
}
remove_na <- cmpfun(remove_na)

find_row_with_string <- function(data, search_string) {
  # Find rows where the value in the first column contains the search_string
  matchingRows <- which(sapply(as.character(data[,1]), grepl, pattern = search_string))
  
  if (length(matchingRows) > 0) {
    return(matchingRows)
  } else {
    return(NULL)
  }
}
find_row_with_string <- cmpfun(find_row_with_string)

get_filetype <- function(path){
  # Get the file extension
  ext <- file_ext(path)
  
  # Remove the dot from the beginning of the extension
  if (substr(ext, 1, 1) == ".") {
    ext <- substr(ext, 2, nchar(ext))
  }
  
  # Return the extension in uppercase letters
  return(toupper(ext))
}

# Spectra Loading
read_csv_filename_x <- function(filename){
    ret <- read.csv(file=filename, sep=",", header=FALSE)
    return.res <- as.numeric(as.vector(ret[ret$V1 %in% "eV per channel",]$V2))/1000
    n <- nrow(ret)
    return.chan.counts <-as.numeric(as.vector(ret$V1[(n-2047):n]))
    return.energy <- return.chan.counts*return.res
    return(return.energy)
}
read_csv_filename_x <- cmpfun(read_csv_filename_x)

read_csv_filename_y <- function(filename){
    ret <- read.csv(file=filename, sep=",", header=FALSE)
    return.live.time <- as.numeric(as.vector(ret[ret$V1 %in% "Live Time",]$V2))
    n <- nrow(ret)
    return.counts <-as.numeric(as.vector(ret$V2[(n-2047):n]))
    return.cps <- return.counts/return.live.time
    return(return.cps)
}
read_csv_filename_y <- cmpfun(read_csv_filename_y)

csvFrameOld <- function(filepath, filename=NULL){
    if(is.null(filename)){
        filename <- as.character(basename(filepath))
    }
    filename <- make.names(filename)
    filename <- sub("[.]csv$", "", filename, ignore.case=TRUE)
    return(data.frame(Energy=read_csv_filename_x(filepath), CPS=read_csv_filename_y(filepath), Spectrum=rep(filename, length(read_csv_filename_x(filepath))), stringsAsFactors=FALSE))
}
csvFrameOld <- cmpfun(csvFrameOld)

csvFrameOG <- function(ret=NULL, filepath, filename=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- as.character(basename(filepath))
    }
    filename <- make.names(filename)
    filename <- sub("[.]csv$", "", filename, ignore.case=TRUE)
    
    if(is.null(ret)){
        ret <- read.csv(file=filepath, sep=",", header=FALSE)
    }
    
    n <- nrow(ret)
    if(ret[nrow(ret), "V1"]=="2048"){
        ret[,"V1"] <- c(ret$V1[1:21], as.vector(seq(0, 2047, 1)))
    }
    
    return.res <- tryCatch(as.numeric(as.vector(ret[ret$V1 %in% "eV per channel",]$V2))/1000, error=function(e) 0.02)
    return.chan.counts <-as.numeric(as.vector(ret$V1[(n-2048):n]))
    return.energy <- if(use_native_calibration==TRUE){
            return.chan.counts*return.res
        } else if(use_native_calibration==FALSE){
            return.chan.counts
        }
    
    return.live.time <- round(as.numeric(as.vector(ret[ret$V1 %in% "Live Time",]$V2)), 2)
    return.counts <-as.numeric(as.vector(ret$V2[(n-2048):n]))
    return.cps <- return.counts/return.live.time
    
    spectra.frame <- data.frame(Energy=return.energy, CPS=return.cps, Spectrum=filename)
    spectra.frame <- spectra.frame[complete.cases(spectra.frame),]
    
    return(spectra.frame)
}


promote_first_row_to_header <- function(df) {
  if (nrow(df) < 1L)
    stop("Data frame has no rows to promote as header.")

  names(df) <- as.character(unlist(df[1, ]))
  df <- df[-1, , drop = FALSE]
  rownames(df) <- NULL
  df
}

csvFrameSimple <- function(ret=NULL, filepath, filename=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- as.character(basename(filepath))
    }
    filename <- make.names(filename)
    filename <- sub("[.]csv$", "", filename, ignore.case=TRUE)
    
    if(is.null(ret)){
        ret <- read.csv(file=filepath, sep=",", header=TRUE)
    } else {
        ret <- promote_first_row_to_header(ret)
    }
    
    colnames(ret) <- c("Energy", "CPS")
    ret$Spectrum <- filename
    ret$Energy <- as.numeric(ret$Energy)
    ret$CPS <- as.numeric(ret$CPS)
    
    if(use_native_calibration==FALSE){
        ret$Energy <- seq(1, nrow(ret), 1)
    }

    return(ret)
}

csvFrame <- function(filepath, filename=NULL, use_native_calibration=TRUE){
    ret <- read.csv(file=filepath, sep=",", header=FALSE)
    if(isTRUE(ret[1,1]=="Energy (keV)")){
        csvFrameSimple(ret=ret, filepath=filepath, filename=filename, use_native_calibration=use_native_calibration)
    } else {
        csvFrameOG(ret=ret, filepath=filepath, filename=filename, use_native_calibration=use_native_calibration)
    }
}


csvFrameMetadata <- function(filepath, filename=NULL, chosen_beam=NULL){
    if(is.null(filename)){
        filename <- as.character(basename(filepath))
    }
    filename <- make.names(filename)
    filename <- sub("[.]csv$", "", filename, ignore.case=TRUE)

    # Instrument determines the anode/detector (never encoded in a CSV) and which header block to parse.
    inst <- tryCatch(get_instrument_and_beams(filepath)$instrument, error=function(e) "Generic")
    if(inst == "Delta") return(deltaFrameMetadata(filepath, chosen_beam=chosen_beam))
    base <- data.frame(Spectrum=filename, eVCh=NA_real_, LiveTime=NA_real_,
                       TubeVoltage=NA_real_, TubeAnode=deconvolution_instrument_anode(inst),
                       TubeFilter=NA_character_, TubeFilterStack=NA_character_, DetectorType="SDD",
                       stringsAsFactors=FALSE)
    ret <- tryCatch(read.csv(file=filepath, sep=",", header=FALSE, stringsAsFactors=FALSE),
                    error=function(e) NULL)
    if(is.null(ret) || !("V1" %in% names(ret))) return(base)
    # first-row numeric values (over all beam/exposure columns) for a header key
    rowval <- function(keys){ i <- which(ret$V1 %in% keys); if(!length(i)) return(numeric(0))
        suppressWarnings(as.numeric(as.character(unlist(ret[i[1], -1])))) }

    if(inst == "Olympus"){
        # Olympus/Vanta multi-beam header block: pick the PRIMARY (highest-kV) beam's settings.
        kv    <- rowval(c("Tube Voltage Set", "Tension du tube réglée"))
        lt    <- rowval(c("Live Time", "Temps actif", "Temps réel actif"))
        slope <- rowval(c("Energy Slope", "Pente énergie", "Pente de tension"))
        fmat  <- rowval("Filter Material"); fthk <- rowval("Filter Thickness")
        okv <- which(is.finite(kv) & kv > 0)
        if(length(okv)){
            j <- okv[which.max(kv[okv])]                       # primary analytical beam
            base$TubeVoltage <- kv[j]
            if(length(fmat) >= j && length(fthk) >= j && is.finite(fmat[j]) && fmat[j] > 0 &&
               is.finite(fthk[j]) && fthk[j] > 0){
                sym <- .z_to_symbol(fmat[j])                    # Filter Material is an atomic number
                if(!is.na(sym)){ base$TubeFilter <- paste(sym, signif(fthk[j], 4)); base$TubeFilterStack <- base$TubeFilter }
            }
            if(length(lt) >= j && is.finite(lt[j])) base$LiveTime <- round(lt[j], 2)
        }
        s <- slope[is.finite(slope) & slope > 0]; if(length(s)) base$eVCh <- s[1]   # keV per channel
    } else if(inst == "Niton"){
        # Niton CSVs carry no hardware block, so only the anode (Ag, set above from the instrument) is known; eVCh comes from the keV column spacing.
        kev <- suppressWarnings(as.numeric(as.character(ret[[1]])))
        d <- suppressWarnings(stats::median(diff(kev[is.finite(kev)]), na.rm=TRUE))
        if(is.finite(d) && d > 0) base$eVCh <- d
    } else {
        # Generic / Bruker S1PXRF: the historical "eV per channel" + "Live Time" rows.
        ev <- rowval("eV per channel"); if(length(ev) && is.finite(ev[1])) base$eVCh <- ev[1] / 1000
        lt <- rowval("Live Time");      if(length(lt) && is.finite(lt[1])) base$LiveTime <- round(lt[1], 2)
    }
    base
}

# Amptek PMCA (.mca) metadata: the tube is not in the file, so the anode is left blank; the detector comes from the filename (CdTe, HPGe, else SDD), LiveTime from LIVE_TIME and eVCh from a "<<CALIBRATION>>" / "LABEL - keV" block when present.
mcaFrameMetadata <- function(filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    fn <- make.names(gsub("[.]mca$", "", filename, ignore.case=TRUE))
    lines <- tryCatch(suppressWarnings(readLines(filepath, warn=FALSE, encoding="latin1")), error=function(e) character(0))
    # Take the last number on the first line matching the key, so any key/value separator (dash, colon or space) parses.
    getnum <- function(key){ ln <- grep(key, lines, value=TRUE, ignore.case=TRUE)[1]
        if(is.na(ln)) return(NA_real_)
        m <- regmatches(ln, gregexpr("[-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?", ln))[[1]]
        if(length(m)) suppressWarnings(as.numeric(m[length(m)])) else NA_real_ }
    lt  <- getnum("^LIVE_TIME")
    # Amptek writes LIVE_TIME 0 at 100% dead time and the readers then divide counts by REAL_TIME, so report that instead.
    if(!is.finite(lt) || lt <= 0) lt <- getnum("^REAL_TIME")
    det <- if(grepl("cdte", fn, ignore.case=TRUE)) "CdTe"
           else if(grepl("hpge|_ge_|\\bge\\b", fn, ignore.case=TRUE)) "HPGe" else "SDD"
    evch <- NA_real_
    ci <- grep("LABEL - keV|<<CALIBRATION>>", lines, ignore.case=TRUE)
    if(length(ci)){
        cal <- lines[seq(ci[1] + 1, min(ci[1] + 8, length(lines)))]
        pr <- lapply(strsplit(trimws(cal), "[ \t]+"), function(p) suppressWarnings(as.numeric(p)))
        pr <- do.call(rbind, pr[vapply(pr, function(v) length(v) >= 2 && all(is.finite(v[1:2])), logical(1))])
        if(!is.null(pr) && nrow(pr) >= 2 && diff(pr[1:2, 1]) != 0) evch <- diff(pr[1:2, 2]) / diff(pr[1:2, 1])
    }
    data.frame(Spectrum=fn, eVCh=evch, LiveTime=if(is.finite(lt)) round(lt, 2) else NA_real_,
               TubeVoltage=NA_real_, TubeAnode=NA_character_, TubeFilter=NA_character_,
               TubeFilterStack=NA_character_, DetectorType=det, stringsAsFactors=FALSE)
}

# Hitachi (.txt) metadata: eVCh from the "Energy Calibration:" slope and LiveTime from "Live Time:"; tube kV and filter are not in the file, and Hitachi handhelds are Rh anode / SDD.
txtFrameMetadataHitachi <- function(lines=NULL, filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    fn <- make.names(gsub("[.]txt$", "", filename, ignore.case=TRUE))
    # Hitachi writes the "Live Time:" and "Energy Calibration:" lines after the data block, so read the whole file, not just the head.
    if(is.null(lines)) lines <- tryCatch(readTXTLines(filepath), error=function(e) character(0))
    evch <- NA_real_
    cal_ln <- grep("Energy Calibration:", lines, value=TRUE, ignore.case=TRUE)[1]
    if(!is.na(cal_ln)){ ec <- tryCatch(extract_hitachi_energy_calibration(cal_ln), error=function(e) NULL)
        if(!is.null(ec) && is.finite(ec$slope)) evch <- ec$slope }
    lt_ln <- grep("Live Time:", lines, value=TRUE, ignore.case=TRUE)[1]
    lt <- if(!is.na(lt_ln)) suppressWarnings(as.numeric(gsub("[^0-9.]", "", sub(".*Live Time:", "", lt_ln)))) else NA_real_
    data.frame(Spectrum=fn, eVCh=evch, LiveTime=if(is.finite(lt)) round(lt, 2) else NA_real_,
               TubeVoltage=NA_real_, TubeAnode=deconvolution_instrument_anode("Hitachi"),
               TubeFilter=NA_character_, TubeFilterStack=NA_character_, DetectorType="SDD", stringsAsFactors=FALSE)
}

# Bruker Esprit (SEM-EDS) metadata: eVCh, live/real time (ms) and the beam's "Primary energy" (kV, as TubeVoltage) come from the header; electron excitation has no anode or filter, and Excitation="electron" lets deconvolution_infer_from_metadata pick the SEM-EDS physics mode.
txtFrameMetadataEsprit <- function(lines=NULL, filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    fn <- make.names(gsub("[.]txt$", "", filename, ignore.case=TRUE))
    if(is.null(lines)) lines <- readTXTLines(filepath)
    rt <- espritValue(lines, "Real time")/1000
    lt <- espritValue(lines, "Life time")/1000
    # readTXTDataEsprit divides by the real time when the live time is missing; report the time the CPS was built with.
    if(!is.finite(lt) || lt <= 0) lt <- rt
    det_ln <- grep("^\\s*Detector type\\s*:", lines, value=TRUE, ignore.case=TRUE)[1]
    det <- if(is.na(det_ln)) NA_character_ else deconvolution_detector_from_model(sub("^[^:]*:\\s*", "", det_ln))
    data.frame(Spectrum=fn, eVCh=espritValue(lines, "Calibration, lin.")/1000,
               LiveTime=if(is.finite(lt)) round(lt, 2) else NA_real_, RealTime=if(is.finite(rt)) round(rt, 2) else NA_real_,
               TubeVoltage=espritValue(lines, "Primary energy"), TubeAnode=NA_character_,
               TubeFilter=NA_character_, TubeFilterStack=NA_character_, DetectorType=if(is.na(det)) "SDD" else det,
               TakeoffAngle=espritValue(lines, "Take off angle"), Excitation="electron", stringsAsFactors=FALSE)
}

txtFrameMetadata <- function(filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    lines <- tryCatch(readTXTLines(filepath), error=function(e) character(0))
    if(isEspritTXT(lines)){
        txtFrameMetadataEsprit(lines=lines, filepath=filepath, filename=filename)
    } else {
        txtFrameMetadataHitachi(lines=lines, filepath=filepath, filename=filename)
    }
}

# Iterate a per-file metadata builder over an uploaded fileInput frame (shiny inFile: datapath/name columns).
fileMetadataProcess <- function(inFile=NULL, builder){
    if(is.null(inFile)) return(NULL)
    dl <- pblapply(seq_len(nrow(inFile)), function(x)
        tryCatch(builder(inFile[x, "datapath"], inFile[x, "name"]), error=function(e) NULL))
    dl <- Filter(Negate(is.null), dl); if(!length(dl)) return(NULL)
    as.data.frame(data.table::rbindlist(dl, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
}

fullSpectraDataTableProcess <- function(inFile=NULL, gainshiftvalue=0){
    
            
        if (is.null(inFile)) return(NULL)
        temp = inFile$name
        temp <- sub("[.]csv$", "", temp)
        id.seq <- seq(1, 2048,1)
        
        n <- length(temp)*id.seq
        
        myfiles.x = pblapply(inFile$datapath, read_csv_filename_x)
        myfiles.y = pblapply(inFile$datapath, read_csv_filename_y)
        
        xrf.x <- data.frame(id.seq, myfiles.x)
        colnames(xrf.x) <- c("ID", temp)
        xrf.y <- data.frame(id.seq, myfiles.y)
        colnames(xrf.y) <- c("ID", temp)
        
        xrf.x <- data.table(xrf.x)
        xrf.y <- data.table(xrf.y)
        
        energy.m <- xrf.x[, list(variable = names(.SD), value = unlist(.SD, use.names = F)), by = ID]
        cps.m <- xrf.y[, list(variable = names(.SD), value = unlist(.SD, use.names = F)), by = ID]
        
        spectra.frame <- data.frame(energy.m$value, cps.m$value, cps.m$variable)
        colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
        data <- spectra.frame
            
    data$Energy <- data$Energy + gainshiftvalue
    
    return(data)
}

fullSpectraProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){
       
           if (is.null(inFile)) return(NULL)
           temp = inFile$name
           temp <- sub("[.]csv$", "", temp)
           id.seq <- seq(1, 2048,1)
           
           n <- length(temp)*id.seq
           
           n.seq <- seq(1, nrow(inFile), 1)
           
           data.list <- pblapply(n.seq, function(x) csvFrame(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], use_native_calibration=use_native_calibration))
           data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
       
       if(gainshiftvalue>0){
           data$Energy <- data$Energy + gainshiftvalue
       }
       
       
       return(data)
   }

fullSpectraMetadataProcess <- function(inFile=NULL, chosen_beam=NULL){
       
           if (is.null(inFile)) return(NULL)
           temp = inFile$name
           temp <- sub("[.]csv$", "", temp)
           id.seq <- seq(1, 2048,1)
           
           n <- length(temp)*id.seq
           
           n.seq <- seq(1, nrow(inFile), 1)
           
           data.list <- pblapply(n.seq, function(x) csvFrameMetadata(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], chosen_beam=chosen_beam))
           data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
       
       return(data)
   }


library(jsonlite)
library(dplyr)
library(tibble)

`%||%` <- function(a, b) if (!is.null(a)) a else b

# 1) Read CloudCal JSON safely (single object, array of objects, or stream of objects)
safe_cloudcal_load <- function(filepath) {
  # Try the simple case first
  obj <- tryCatch(fromJSON(filepath, simplifyVector = FALSE), error = identity)
  if (!inherits(obj, "error")) {
    # Coerce to a list of "analyses"
    if (is.list(obj) && !is.null(obj$spectra)) return(list(obj))
    if (is.list(obj)) return(obj) # already a list/array of records
  }
  # Fallback: treat file as a stream of JSON objects (NDJSON or comma-separated)
  txt <- readLines(filepath, warn = FALSE)
  txt <- trimws(txt)
  txt <- txt[nzchar(txt)]
  # Several top-level objects without an enclosing [ ... ] are wrapped into an array before parsing.
  if (length(txt)) {
    joined <- paste(txt, collapse = "\n")
    if (!grepl("^\\s*\\[", joined) && grepl("\\}\\s*,?\\s*\\{", joined)) {
      joined <- paste0("[", joined, "]")
    }
    obj2 <- fromJSON(joined, simplifyVector = FALSE)
    if (is.list(obj2) && !is.null(obj2$spectra)) return(list(obj2))
    if (is.list(obj2)) return(obj2)
  }
  stop("Unrecognized JSON layout; could not parse as object, array, or stream.")
}

# 2) Pull all analyses that actually have spectra
.find_spectra_analyses <- function(records) {
  Filter(function(r) is.list(r) && !is.null(r$spectra) && length(r$spectra) > 0, records)
}

# 3) Choose the best analysis for plotting (prefer NORMAL/SAMPLE with spectra)
.choose_primary_analysis <- function(records) {
  cand <- .find_spectra_analyses(records)
  if (!length(cand)) stop("No analyses with spectra found.")
  # Prefer NORMAL/SAMPLE types; else first with spectra
  score <- vapply(cand, function(r) {
    tt <- toupper(as.character(r$analysis$testType %||% ""))
    if (tt %in% c("NORMAL","SAMPLE")) 2L else if (nzchar(tt)) 1L else 0L
  }, integer(1))
  cand[[ which.max(score) ]]
}

# 4) List exposure numbers (union across all analyses with spectra)
get_exposure_numbers <- function(filepath) {
  recs <- safe_cloudcal_load(filepath)
  cand <- .find_spectra_analyses(recs)
  if (!length(cand)) stop("No spectra entries in JSON.")
  exp_vec <- unlist(lapply(cand, function(r) vapply(r$spectra, function(s) as.numeric(s$exposureNumber %||% NA_real_), numeric(1))), use.names = FALSE)
  as.character(sort(unique(na.omit(exp_vec))))
}

# 5) Find first "Sample ID" recursively
.find_sample_id <- function(x) {
  if (is.list(x)) {
    if (!is.null(x[["Sample ID"]])) return(as.character(x[["Sample ID"]]))
    for (nm in names(x)) {
      got <- .find_sample_id(x[[nm]])
      if (!is.null(got)) return(got)
    }
  }
  NULL
}

# 6) Live time helper (be forgiving with key names)
.get_live_time <- function(s) {
  for (k in c("liveTimeFromHardware","liveTime","live_time","live_time_from_hardware")) {
    v <- s[[k]]
    if (!is.null(v)) {
      v <- as.numeric(v)
      if (!is.na(v) && v > 0) return(v)
    }
  }
  NA_real_
}

# 7) Get sample identifier from a record (prefer testInfo['Sample ID'], fallback to tidName)
.get_sample_name <- function(rec, fallback = "Unknown") {
  # First try testInfo$`Sample ID`
  sample_id <- rec$testInfo$`Sample ID`
  if (!is.null(sample_id) && nzchar(as.character(sample_id))) {
    return(as.character(sample_id))
  }
  # Fallback to analysis$tidName
  tid <- rec$analysis$tidName
  if (!is.null(tid) && nzchar(as.character(tid))) {
    return(as.character(tid))
  }
  # Final fallback
  fallback
}

# 8) Read one beam as Energy/CPS/Spectrum from a possibly multi-record file
readJSONFile <- function(filepath, chosen_beam = "1") {
  exposureNumber <- as.integer(chosen_beam)
  if (length(exposureNumber) != 1L || is.na(exposureNumber))
    stop("chosen_beam must be a single integer-like value")

  recs <- safe_cloudcal_load(filepath)
  rec  <- .choose_primary_analysis(recs)

  spectra <- rec$spectra
  if (!is.list(spectra) || !length(spectra)) stop("No spectra found.")

  beam_idx <- which(vapply(spectra, function(s) isTRUE(s$exposureNumber == exposureNumber), logical(1)))
  if (!length(beam_idx)) stop(sprintf("No spectrum with exposureNumber == %s found.", exposureNumber))
  s <- spectra[[beam_idx[1]]]

  counts <- as.numeric(s$data)
  if (!length(counts)) stop("Selected spectrum has no 'data' counts.")

  lt <- .get_live_time(s)
  if (is.na(lt) || lt <= 0) stop("Missing or non-positive live time.")

  e_off   <- as.numeric(s$energyOffset)
  e_slope <- as.numeric(s$energySlope)
  if (is.na(e_off) || is.na(e_slope)) stop("Missing energyOffset/energySlope.")

  ch <- seq_along(counts) - 1L
  tibble(
    Energy   = e_off + e_slope * ch,
    CPS      = counts / lt,
    Spectrum = .get_sample_name(rec, basename(filepath))
  )
}

# 9) Process all records in a JSON file for the chosen beam into one data.frame with Energy, CPS and Spectrum columns
readJSONAllRecords <- function(filepath, chosen_beam = "1", filename = NULL) {
  exposureNumber <- as.integer(chosen_beam)
  if (length(exposureNumber) != 1L || is.na(exposureNumber))
    stop("chosen_beam must be a single integer-like value")

  recs <- safe_cloudcal_load(filepath)

  # Find all records with spectra (skip CALCHECK and other non-sample records)
  sample_recs <- Filter(function(r) {
    if (!is.list(r) || is.null(r$spectra) || length(r$spectra) == 0) return(FALSE)
    test_type <- toupper(as.character(r$analysis$testType %||% ""))
    # Include NORMAL and SAMPLE types, exclude CALCHECK
    test_type %in% c("NORMAL", "SAMPLE")
  }, recs)

  if (!length(sample_recs)) {
    stop("No NORMAL/SAMPLE records with spectra found in JSON file.")
  }

  # Process each record
  result_list <- lapply(sample_recs, function(rec) {
    spectra <- rec$spectra

    # Find spectrum with matching exposure number
    beam_idx <- which(vapply(spectra, function(s) isTRUE(s$exposureNumber == exposureNumber), logical(1)))

    # Skip this record if it doesn't have the requested beam
    if (!length(beam_idx)) return(NULL)

    s <- spectra[[beam_idx[1]]]

    counts <- as.numeric(s$data)
    if (!length(counts)) return(NULL)

    lt <- .get_live_time(s)
    if (is.na(lt) || lt <= 0) return(NULL)

    e_off   <- as.numeric(s$energyOffset)
    e_slope <- as.numeric(s$energySlope)
    if (is.na(e_off) || is.na(e_slope)) return(NULL)

    ch <- seq_along(counts) - 1L

    # Get sample name
    sample_name <- .get_sample_name(rec, paste0("Sample_", rec$analysis$testId %||% "Unknown"))

    data.frame(
      Energy   = e_off + e_slope * ch,
      CPS      = counts / lt,
      Spectrum = rep(sample_name, length(counts)),
      stringsAsFactors = FALSE
    )
  })

  # Remove NULL entries (records without the requested beam)
  result_list <- Filter(Negate(is.null), result_list)

  if (!length(result_list)) {
    stop(sprintf("No records found with exposureNumber == %s", exposureNumber))
  }

  # Combine all records
  result <- do.call(rbind, result_list)

  # Make spectrum names unique if there are duplicates
  result$Spectrum <- make.names(result$Spectrum, unique = FALSE)

  return(result)
}

# 10) Process JSON file(s) - wrapper for single or multiple files
readJSONProcess <- function(inFile = NULL, filepath = NULL, chosen_beam = "1") {
  # Handle both inFile (Shiny upload) and filepath (direct path) inputs
  if (!is.null(inFile)) {
    # Shiny file input - can be multiple files
    if (is.data.frame(inFile)) {
      # Multiple files uploaded
      result_list <- lapply(seq_len(nrow(inFile)), function(i) {
        tryCatch(
          readJSONAllRecords(inFile$datapath[i], chosen_beam = chosen_beam, filename = inFile$name[i]),
          error = function(e) {
            warning(paste("Error processing", inFile$name[i], ":", e$message))
            NULL
          }
        )
      })
      result_list <- Filter(Negate(is.null), result_list)
      if (!length(result_list)) stop("No valid JSON data could be processed.")
      result <- do.call(rbind, result_list)
    } else {
      # Single file
      result <- readJSONAllRecords(inFile$datapath, chosen_beam = chosen_beam, filename = inFile$name)
    }
  } else if (!is.null(filepath)) {
    # Direct filepath
    result <- readJSONAllRecords(filepath, chosen_beam = chosen_beam)
  } else {
    stop("Either inFile or filepath must be provided")
  }

  return(result)
}


netCountsProcess <- function(inFile=NULL){
    
        if (is.null(inFile)) return(NULL)
                
        n <- length(inFile$name)
        net.names <- gsub("\\@.*","",inFile$name)
        
        myfiles = pblapply(inFile$datapath,  read_csv_net)
        
        
        myfiles.frame.list <- pblapply(myfiles, data.frame, stringsAsFactors=FALSE)
        nms = unique(unlist(pblapply(myfiles.frame.list, names)))
        myfiles.frame <- as.data.frame(data.table::rbindlist(lapply(myfiles.frame.list, "[", nms), use.names=TRUE, fill=TRUE))
        myfiles.frame <- as.data.frame(sapply(myfiles.frame, as.numeric))
        
        united.frame <- data.frame(net.names, myfiles.frame)
        colnames(united.frame) <- c("Spectrum", names(myfiles.frame))
    
    united.frame <- as.data.frame(united.frame)
    return(united.frame)
    
}

not_all_na <- function(x) any(!is.na(x))
not_any_na <- function(x) all(!is.na(x))

importCSVFrame <- function(filepath, chosen_beam="1"){
    csv_import <- read.csv(filepath, header=F, stringsAsFactors=FALSE)
    
    if(csv_import[1, "V1"]=="Std#"){
        importCSVFrameBasic(filepath=filepath, chosen_beam=chosen_beam)
    } else if(csv_import[1, "V1"]=="sep="){
        importCSVFrameDetailed(csv_import=csv_import, chosen_beam=chosen_beam)
    } else {
        importCSVFrameNaive(csv_import=csv_import[,-1])
    }

}
importCSVFrame <- cmpfun(importCSVFrame)

importCSVFrame <- function(filepath, chosen_beam="1"){
    instrument <- get_instrument_and_beams(filepath)$instrument
    
    if(instrument=="Niton"){
        importNiton(filepath, chosen_beam=chosen_beam)
    } else if(instrument=="Delta"){
        importDelta(filepath, chosen_beam=chosen_beam)
    } else if(instrument=="Olympus"){
        csv_import <- read.csv(filepath, header=F, stringsAsFactors=FALSE)
        importCSVFrameDetailed(csv_import, chosen_beam=chosen_beam)
    } else {
        importCSVFrameNaive(filepath=filepath)
    }

}
importCSVFrame <- cmpfun(importCSVFrame)

importCSVFrameNaive <- function(filepath=NULL, csv_import=NULL){
    if(is.null(csv_import)){
        csv_import <- read.csv(filepath)[,-1]
    }
    
   
    spectra_frame <- reshape2::melt(csv_import, id="Energy")
    colnames(spectra_frame) <- c("Energy", "Spectrum", "CPS")
    return(spectra_frame)
}

importCSVFrameBasic <- function(filepath, chosen_beam="1"){
    csv.frame <- read.csv(filepath)
    metadata <- csv.frame[1,]
    spectra.data <- csv.frame[-1,]
    
    melt.frame <- reshape2::melt(spectra.data, id="Std.")
    data.frame(Energy=as.numeric(as.vector(melt.frame$Std.)), CPS=as.numeric(as.vector(melt.frame$value)), Spectrum=as.vector(melt.frame$variable), stringsAsFactors=FALSE)
}
importCSVFrameBasic <- cmpfun(importCSVFrameBasic)

uniqueBeamsDetailed <- function(csv_import, chosen_beam = "1") {
    # Remove columns where all values are NA
    csv_import <- csv_import %>% select_if(~ !all(is.na(.)))
    
    # Remove the first row if it's not needed (adjust as necessary)
     csv_import <- csv_import[-1, ]
    
    # Get the "Exposure Number" row
    exposure_row <- csv_import %>% filter(V1 == "Exposure Number")
    
    if (nrow(exposure_row) == 0) {
        stop("The row 'Exposure Number' was not found in the data.")
    }
    
    # Get exposure numbers from the exposure row, excluding the first column (V1)
    exposure_numbers <- as.character(unlist(exposure_row[1, -1]))
    
    # Identify columns that match the chosen beam
    matching_columns <- which(exposure_numbers == chosen_beam)
    
    if (length(matching_columns) == 0) {
        stop(paste("No data found for Exposure Number", chosen_beam))
    }
    
    # Keep the first column (V1) and the columns that match the chosen beam
    columns_to_keep <- c(1, matching_columns + 1)  # +1 to account for V1
    filtered_csv_import <- csv_import[, columns_to_keep]
    
    return(filtered_csv_import)
}
uniqueBeamsDetailed <- cmpfun(uniqueBeamsDetailed)

get_instrument_and_beams <- function(filepath) {
  header_lines <- readLines(filepath, n = 20, warn = FALSE)

  if (is_delta_csv(header_lines)) {
    instrument <- "Delta"
    beam_names <- unique(readDeltaCSV(filepath)$Exposure)
    beam_names <- beam_names[!is.na(beam_names) & nzchar(beam_names)]

  # Check if any header line contains "Main Range" (Company 1)
  } else if (any(grepl("Main Range", header_lines))) {
    instrument <- "Niton"
    
    # Niton CSVs have a header line with beam names like:
    # keV    418(Main Range)    418(Low Range)    418(High Range)
    df <- read.csv(filepath, sep = ",", nrows = 20)
    
    # Beam names are the parenthesised part of each column name (dots after read.csv), with the "keV" column dropped.
    beam_names <- unique(gsub("\\.", " ", sub("\\.$", "", sub("^[^.]+\\.", "", colnames(df)))))
    beam_names <- beam_names[!beam_names %in% "keV"]
    
  } else if (any(grepl("Exposure Number|exposition", header_lines, ignore.case = TRUE))) {
    instrument <- "Olympus"

    # Olympus CSVs keep their metadata in a header block; find the row whose first column is "Exposure Number" or, in French files, contains "exposition".
    df <- read.csv(filepath, sep = ",", header=FALSE, nrows = 20)

    # Find the row where the first column contains exposure number info
    exp_row_index <- which(df[, 1] == "Exposure Number")
    if (length(exp_row_index) == 0) {
      # Try French - use grep for typographic apostrophe compatibility
      exp_row_index <- grep("exposition", df[, 1], ignore.case = TRUE)[1]
    }

    if (length(exp_row_index) == 0 || is.na(exp_row_index)) {
      stop("Could not find a row with 'Exposure Number' or 'exposition' in the first column!")
    }
    
    # Extract that row (as a data frame row)
    exposure_row <- df[exp_row_index, ]

    # Get all unique values from that row, excluding the first column (the label)
    unique_beams <- unique(as.character(unlist(exposure_row[-1])))
    beam_names <- unique_beams[!is.na(unique_beams)]
    
    
  } else {
    instrument <- "Generic"
    beam_names <- character(0)
  }

  return(list(instrument = instrument, beams = beam_names))
}

uniqueBeams <- function(filepath){
    file_check <- get_instrument_and_beams(filepath)
    file_check$beams
}

pdzBeams <- function(filepath){
    # Beam (spectrum) numbers available in a PDZ file, counted with rPDZ::getPDZSpectrumCount.
    num_spectra <- getPDZSpectrumCount(filepath)
    as.character(seq_len(num_spectra))
}

detect_csv_type <- function(filepath) {
    # Auto-detect CSV format to determine if beam selection is needed
    # Returns list with: type, instrument, needs_beam_selection
    header_lines <- readLines(filepath, n = 20, warn = FALSE)

    # Olympus Delta format (multi-exposure) - TestID header block with an ExposureNum row
    if (is_delta_csv(header_lines)) {
        return(list(type = "aggregate", instrument = "Delta", needs_beam_selection = TRUE))
    }

    # Niton format (multi-beam) - has "Main Range" in header
    if (any(grepl("Main Range", header_lines))) {
        return(list(type = "aggregate", instrument = "Niton", needs_beam_selection = TRUE))
    }

    # Olympus/Vanta format (multi-beam) - has "Exposure Number" or "exposition"
    if (any(grepl("Exposure Number|exposition", header_lines, ignore.case = TRUE))) {
        return(list(type = "aggregate", instrument = "Olympus", needs_beam_selection = TRUE))
    }

    # Wide (aggregate) CSV without beam info: an Energy column plus one column per sample.
    first_line <- header_lines[1]
    fields <- strsplit(first_line, ",")[[1]]
    if (length(fields) > 3 && any(grepl("^\\s*\"?Energy\"?\\s*$", fields, ignore.case = TRUE))) {
        return(list(type = "aggregate", instrument = "Generic", needs_beam_selection = FALSE))
    }

    # Simple/single-spectrum CSV (SciApps, Bruker, generic)
    return(list(type = "simple", instrument = "Generic", needs_beam_selection = FALSE))
}

# Olympus Delta CSV exports put a header block (TestID, ExposureNum, Offset, Slope, Livetime, ... TimeStamp) above raw counts, one column per exposure; the first header cell carries a UTF-8 BOM.
is_delta_csv <- function(header_lines){
    length(header_lines) > 0 && grepl("^[^,]{0,3}\"?TestID\"?,", header_lines[1], useBytes=TRUE) &&
        any(grepl("^\"?ExposureNum\"?,", header_lines))
}

# Header fields and count matrix of a Delta CSV, one entry per exposure column; empty trailing columns are dropped and the counts run from the first row after the header block, capped at NumData.
readDeltaCSV <- function(filepath){
    raw <- read.csv(filepath, header=FALSE, stringsAsFactors=FALSE, colClasses="character", fileEncoding="UTF-8-BOM")
    raw[[1]] <- sub("^\ufeff", "", raw[[1]])
    label <- trimws(raw[[1]])
    first_data <- which(!nzchar(label) | is.na(raw[[1]]))[1]
    if(is.na(first_data)) stop("No count rows found in Delta CSV.")
    keep <- which(nzchar(trimws(as.character(unlist(raw[1, -1])))) ) + 1
    head_block <- raw[seq_len(first_data - 1), c(1, keep), drop=FALSE]
    field <- function(key, numeric=TRUE){
        i <- which(label[seq_len(first_data - 1)] == key)
        if(!length(i)) return(rep(NA, length(keep)))
        v <- trimws(as.character(unlist(head_block[i[1], -1])))
        if(numeric) suppressWarnings(as.numeric(v)) else v
    }
    counts <- raw[first_data:nrow(raw), keep, drop=FALSE]
    counts <- apply(counts, 2, function(x) suppressWarnings(as.numeric(x)))
    if(is.null(dim(counts))) counts <- matrix(counts, ncol=length(keep))
    n_data <- field("NumData")
    n_data <- n_data[is.finite(n_data) & n_data > 0]
    if(length(n_data)) counts <- counts[seq_len(min(nrow(counts), max(n_data))), , drop=FALSE]
    list(TestID=field("TestID", numeric=FALSE), Exposure=field("ExposureNum", numeric=FALSE),
         Offset=field("Offset"), Slope=field("Slope"), LiveTime=field("Livetime"),
         TubeVoltage=field("TubeVoltageSet"), TubeCurrent=field("TubeCurrentSet"),
         FilterPosition=field("FilterPosition"), TimeStamp=field("TimeStamp", numeric=FALSE),
         Counts=counts)
}

# Spectrum names for the chosen exposure's columns: the TestID in the make.names form the calibration page gives every spectrum, so names and live times match on both pages, made unique in case a test was repeated.
deltaSpectrumNames <- function(delta, columns){
    make.names(delta$TestID[columns], unique=TRUE)
}

# Spectra for one exposure: each column gets its own energy axis from its Offset and Slope (offsets drift a few eV between tests), and counts are divided by that column's live time so CPS matches the PDZ readers.
importDelta <- function(filepath, chosen_beam="1"){
    delta <- readDeltaCSV(filepath)
    columns <- which(delta$Exposure == as.character(chosen_beam))
    if(!length(columns)) stop(paste("No data found for Exposure Number", chosen_beam))
    names_out <- deltaSpectrumNames(delta, columns)
    channels <- seq_len(nrow(delta$Counts)) - 1
    frames <- lapply(seq_along(columns), function(k){
        j <- columns[k]
        lt <- delta$LiveTime[j]
        cps <- if(is.finite(lt) && lt > 0) delta$Counts[, j] / lt else delta$Counts[, j]
        data.frame(Energy=delta$Offset[j] + delta$Slope[j] * channels, CPS=cps, Spectrum=names_out[k], stringsAsFactors=FALSE)
    })
    as.data.frame(data.table::rbindlist(frames))
}

# Per-spectrum metadata for one exposure, named as importDelta names the spectra so live times match each spectrum; without a chosen exposure the highest-kV one is used. The file does not record the anode, detector or what FilterPosition holds, so those stay at the Olympus defaults or blank.
deltaFrameMetadata <- function(filepath, chosen_beam=NULL){
    delta <- readDeltaCSV(filepath)
    if(is.null(chosen_beam) || !as.character(chosen_beam) %in% delta$Exposure){
        kv <- delta$TubeVoltage
        chosen_beam <- if(any(is.finite(kv))) delta$Exposure[which.max(kv)] else delta$Exposure[1]
    }
    columns <- which(delta$Exposure == as.character(chosen_beam))
    data.frame(Spectrum=deltaSpectrumNames(delta, columns), eVCh=delta$Slope[columns],
               LiveTime=round(delta$LiveTime[columns], 2), TubeVoltage=delta$TubeVoltage[columns],
               TubeAnode=deconvolution_instrument_anode("Olympus"), TubeFilter=NA_character_,
               TubeFilterStack=NA_character_, DetectorType="SDD", stringsAsFactors=FALSE)
}

importNiton <- function(filepath, chosen_beam="Main Range"){
    csv_import <- read.csv(filepath)
    
    beam_cols <- grep(make.names(chosen_beam), names(csv_import), value = TRUE)
    csv_range <- csv_import[, beam_cols, drop = FALSE]
    data_list <- list()
    for(i in beam_cols){
        data_list[[i]] <- data.frame(Spectrum=i, Energy=csv_import$keV, CPS=as.numeric(csv_import[,i]))
    }
    spectra_frame <- as.data.frame(data.table::rbindlist(data_list))
    spectra_frame$Spectrum <- gsub(paste0(".", make.names(chosen_beam), "."), "", spectra_frame$Spectrum)
    spectra_frame
}

importCSVFrameDetailed <- function(csv_import, chosen_beam="1"){
    csv_import <- csv_import %>% select_if(not_all_na)
    csv_import <- csv_import[-1,]

    # Find the exposure-number row in English or French, falling back to grep because the French label may use a typographic apostrophe.
    exp_row_idx <- which(csv_import$V1 %in% c("Exposure Number", "Numéro d'exposition"))
    if(length(exp_row_idx) == 0) {
        # Fallback - look for any row containing "Exposure" or "exposition"
        exp_row_idx <- grep("Exposure Number|exposition", csv_import$V1, ignore.case = TRUE)[1]
    }
    beams <- as.vector((unlist(csv_import[exp_row_idx, -1])))
    unique_beams <- unique(beams)

    # Data rows have a numeric first column (energy) or an empty one (counts only).
    v1_numeric <- suppressWarnings(as.numeric(as.character(csv_import$V1)))
    data_row_mask <- !is.na(v1_numeric) | (csv_import$V1 == "" | is.na(csv_import$V1))

    # Keep only rows that look like data, dropping rows whose first column contains a metadata keyword.
    metadata_keywords <- c("Date", "Time", "Reading", "Exposure", "Energy", "Real Time",
                           "Live Time", "Probe", "Tube", "Filter", "Reset", "Counts",
                           "Rate", "Pressure", "Temperature", "Multiplier", "Step",
                           "Material", "Diameter", "Thickness", "Clip", "Pileup", "Width",
                           "Data", "sep=", "Numéro", "Pente", "Décalage", "Temps", "Sonde",
                           "Tension", "Filtre", "Réinitialiser", "Coups", "Taux", "Pression",
                           "Température", "Superpositions", "Rejets")
    is_metadata <- sapply(csv_import$V1, function(x) any(sapply(metadata_keywords, function(k) grepl(k, x, ignore.case = TRUE))))
    data_row_mask <- data_row_mask & !is_metadata

    csv_frame <- csv_import[data_row_mask, c(TRUE, beams == chosen_beam)]
    csv_index <- csv_import[, c(TRUE, beams == chosen_beam)]

    spectra.data <- as.data.frame(apply(csv_frame, 2, function(x) as.numeric(as.character(x))), stringsAsFactors=FALSE)
    colnames(spectra.data) <- csv_index[3,]
    colnames(spectra.data)[1] <- "Energy"

    # Check if Energy column has valid values or needs to be calculated
    energy_values <- spectra.data$Energy
    has_valid_energy <- !all(is.na(energy_values) | energy_values == 0)

    if (!has_valid_energy) {
        # Without valid energies, compute them from the Energy Slope and Energy Offset metadata rows (English or French labels).
        slope_row_idx <- which(csv_import$V1 %in% c("Energy Slope", "Pente de tension", "Pente énergie"))
        offset_row_idx <- which(csv_import$V1 %in% c("Energy Offset", "Décalage de tension", "Décalage énergie"))

        if (length(slope_row_idx) > 0 && length(offset_row_idx) > 0) {
            # Get first non-NA value from the chosen beam columns
            slope_values <- as.numeric(as.character(unlist(csv_import[slope_row_idx[1], -1])))
            offset_values <- as.numeric(as.character(unlist(csv_import[offset_row_idx[1], -1])))

            # Use first valid slope and offset (they should be the same across columns)
            slope <- slope_values[!is.na(slope_values)][1]
            offset <- offset_values[!is.na(offset_values)][1]

            if (!is.na(slope) && !is.na(offset)) {
                # Calculate energy: Energy = Offset + Slope * channel_index (0-based)
                n_channels <- nrow(spectra.data)
                spectra.data$Energy <- offset + slope * (0:(n_channels - 1))
            }
        }
    }

    melt.frame <- reshape2::melt(spectra.data, id="Energy")
    data.frame(Energy=as.numeric(as.vector(melt.frame$Energy)), CPS=as.numeric(as.vector(melt.frame$value)), Spectrum=as.vector(melt.frame$variable), stringsAsFactors=FALSE)
}
importCSVFrameDetailed <- cmpfun(importCSVFrameDetailed)

# Lines of a .txt spectrum in its own encoding: Bruker Esprit exports UTF-16LE without a BOM, so UTF-16 is detected from the BOM or NUL-byte pattern and decoded; anything else is read as latin1.
readTXTLines <- function(filepath){
    bytes <- readBin(filepath, "raw", n=file.size(filepath))
    nul <- as.raw(0)
    enc <- if(length(bytes) < 2){
        NA_character_
    } else if(bytes[1]==as.raw(0xFF) && bytes[2]==as.raw(0xFE)){
        "UTF-16LE"
    } else if(bytes[1]==as.raw(0xFE) && bytes[2]==as.raw(0xFF)){
        "UTF-16BE"
    } else if(bytes[2]==nul){
        "UTF-16LE"
    } else if(bytes[1]==nul){
        "UTF-16BE"
    } else {
        NA_character_
    }
    if(is.na(enc)) return(suppressWarnings(readLines(filepath, warn=FALSE, encoding="latin1")))
    if(length(bytes) %% 2) bytes <- bytes[-length(bytes)]
    text <- sub("^\ufeff", "", iconv(list(bytes), from=enc, to="UTF-8"))
    strsplit(text, "\r?\n")[[1]]
}

# Bruker Esprit's .txt export: a "Bruker Nano"/"Esprit" banner, a "Key: value" header, then an "Energy Counts" block.
isEspritTXT <- function(lines){
    any(grepl("Bruker|Esprit", head(lines, 3), ignore.case=TRUE)) && any(grepl("^\\s*Energy\\s+Counts\\s*$", lines))
}

# Numeric value of an Esprit "Key: value" header line, or NA if absent.
espritValue <- function(lines, key){
    ln <- grep(paste0("^\\s*", key, "\\s*:"), lines, value=TRUE, ignore.case=TRUE)[1]
    if(is.na(ln)) return(NA_real_)
    suppressWarnings(as.numeric(trimws(sub("^[^:]*:", "", ln))))
}

extract_hitachi_energy_calibration <- function(line) {
  # Match pattern: Energy Calibration: -0.010000 keV 0.025033 keV/channel
  pattern <- "Energy Calibration:\\s*([-+]?[0-9]*\\.?[0-9]+)\\s*keV\\s*([-+]?[0-9]*\\.?[0-9]+)\\s*keV/channel"
  
  m <- regexec(pattern, line)
  matches <- regmatches(line, m)
  
  if (length(matches[[1]]) == 3) {
    intercept <- as.numeric(matches[[1]][2])
    slope <- as.numeric(matches[[1]][3])
    return(list(intercept = intercept, slope = slope))
  } else {
    warning("No valid energy calibration line found.")
    return(NULL)
  }
}

readTXTDataHitachi <- function(file=NULL, filepath, filename=NULL, use_native_calibration=TRUE){
    
        if(is.null(filename)){
            filename <- basename(filepath)
        }
        filename <- make.names(sub("[.]txt$", "", filename, ignore.case=TRUE))
        
        if(is.null(file)){
             text <- read.table(filepath, sep=",", fill=TRUE, header=FALSE)
         } else {
             text <- file
         }
        channels = seq(1, as.numeric(text[1,1])-1, 1)
        
        energy_cal <- extract_hitachi_energy_calibration(text[find_row_with_string(text, "Energy Calibration: "),])
        
        energies <- if(use_native_calibration==TRUE){
            channels*energy_cal$slope + energy_cal$intercept
        } else {
            channels
        }
        
        counts <- as.numeric(text[2:as.numeric(text[1,1])+1,])
        
        live_time <- as.numeric(gsub(" s", "", gsub("Live Time: ", "", text[as.numeric(find_row_with_string(text, "Live Time:")[1]),])))
        
        live_counts <- counts/live_time
    
    data.frame(Energy=energies, CPS=live_counts, Spectrum=filename)
}
    

readTXTDataOG <- function(file=NULL, filepath, filename=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]txt$", "", filename, ignore.case=TRUE))
   
   if(is.null(file)){
        text <- read.table(filepath, sep=",", fill=TRUE, header=FALSE)
    } else {
        text <- file
    }
    
    channels <- seq(1, length(text$V1)-4, 1)
    counts <- as.numeric(as.character(text$V1[5:length(text$V1)]))
    filename.vector <- rep(filename, length(text$V1)-4)

    energy <- if(use_native_calibration==TRUE){
        channels*as.numeric(substr(gsub("Elin=", "", as.character(text$V1[2])), 1, 4))
    } else if(use_native_calibration==FALSE){
        channels
    }
    
    data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE)
    
}
readTXTDataOG <- cmpfun(readTXTDataOG)

# Bruker Esprit (SEM-EDS) .txt reader: the "Energy Counts" block already holds energies in keV, and Real/Life time are in ms.
readTXTDataEsprit <- function(lines=NULL, filepath, filename=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(gsub("[.]txt$", "", filename, ignore.case=TRUE))

    if(is.null(lines)){
        lines <- readTXTLines(filepath)
    }
    start <- grep("^\\s*Energy\\s+Counts\\s*$", lines)[1]
    spectrum <- read.table(text=lines[(start+1):length(lines)], header=FALSE)

    live_time <- espritValue(lines, "Life time")/1000
    if(!is.finite(live_time) || live_time <= 0) live_time <- espritValue(lines, "Real time")/1000
    # Neither time present: keep raw counts rather than NA/Inf CPS.
    if(!is.finite(live_time) || live_time <= 0) live_time <- 1

    energy <- if(use_native_calibration==TRUE){
        spectrum[,1]
    } else {
        seq(1, nrow(spectrum), 1)
    }

    data.frame(Energy=energy, CPS=spectrum[,2]/live_time, Spectrum=filename, stringsAsFactors=FALSE)
}

readTXTData <- function(filepath, filename=NULL, use_native_calibration=TRUE){

    # Sniff before read.table, which can't parse Esprit's UTF-16 exports.
    lines <- readTXTLines(filepath)

    if(isEspritTXT(lines)){
        readTXTDataEsprit(lines=lines, filepath=filepath, filename=filename, use_native_calibration=use_native_calibration)
    } else {
        file <- read.table(filepath, sep=",", fill=TRUE, header=FALSE)

        if(file[1,1]==2048){
            readTXTDataHitachi(file=file, filepath=filepath, filename=filename, use_native_calibration=use_native_calibration)
        } else {
            readTXTDataOG(file=file, filepath=filepath, filename=filename, use_native_calibration=use_native_calibration)
        }
    }
    
}

readTXTProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){
    
        if (is.null(inFile)) return(NULL)
        
        n <- length(inFile$datapath)
        names <- inFile$name
        
        n.seq <- seq(1, nrow(inFile), 1)
        
        data.list <- pblapply(n.seq, function(x) readTXTData(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], use_native_calibration=use_native_calibration))
        data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
    
    if(gainshiftvalue>0){
        data$Energy <- data$Energy + gainshiftvalue
    }
    return(data)
    
}

read_csv_net <- function(filepath) {
    
    ret <- read.csv(file=filepath, sep=",", header=TRUE)
    element <- ret$Element
    line <- ret$Line
    net <- ret$Net
    background <- ret$Backgr.
    eline <- paste(element, line, sep="-")
    
    simple.table <- data.frame(net, stringsAsFactors=FALSE)
    colnames(simple.table) <- NULL
    simple.transpose <- as.data.frame(t(simple.table), stringsAsFactors=FALSE)
    colnames(simple.transpose) <- eline
    
    simple.transpose
    
}
read_csv_net <- cmpfun(read_csv_net)


readSPTData <- function(filepath, filename, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]spt$", "", filename))
    filename.vector <- rep(filename, 4096)
    
    meta <- paste0(readLines(filepath, n=16),collapse=" ")
    meta.split <- strsplit(meta, " ")
    chan.1 <- as.numeric(meta.split[[1]][32])
    energy.1 <- as.numeric(sub(",", ".", meta.split[[1]][33], fixed = TRUE))
    chan.2 <- as.numeric(meta.split[[1]][34])
    energy.2 <- as.numeric(sub(",", ".", meta.split[[1]][35], fixed = TRUE))
    
    channels <- c(chan.1, chan.2)
    energies <- c(energy.1, energy.2)
    
    energy.cal <- lm(energies~ channels)
    
    time <- as.numeric(meta.split[[1]][17])/1000
    
    raw <- read.table(filepath, skip=16)
    cps <- raw[,1]/time
    newdata <- as.data.frame(seq(1, 4096, 1), stringsAsFactors=FALSE)
    colnames(newdata) <- "channels"
    energy <- if(use_native_calibration==TRUE){
        as.vector(predict.lm(energy.cal, newdata=newdata))
        } else if(use_native_calibration==FALSE){
            seq(1, 4096, 1)
        }
    energy2 <- newdata[,1]*summary(energy.cal)$coef[2]
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
}
readSPTData <- cmpfun(readSPTData)

readElioProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){

        if (is.null(inFile)) return(NULL)
        
        n <- length(inFile$datapath)
        names <- inFile$name
        
        n.seq <- seq(1, nrow(inFile), 1)
        
        data.list <- pblapply(n.seq, function(x) readSPTData(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], use_native_calibration=use_native_calibration))
        data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
    
    if(gainshiftvalue>0){
        data$Energy <- data$Energy + gainshiftvalue
    }
    return(data)
}

# Energy calibration from an Itrax settings (.dfl) file: a list of slope (keV/channel) and offset (keV), NULL when absent.
parseDFLFile <- function(dfl_path) {
    if (is.null(dfl_path) || !file.exists(dfl_path)) {
        return(list(slope = NULL, offset = NULL))
    }

    lines <- readLines(dfl_path, warn = FALSE)

    # Look for "keV/channel 2" and "energy offset 2" in [detector parameters] section
    slope <- NULL
    offset <- NULL

    for (line in lines) {
        line <- trimws(line)
        if (grepl("^keV/channel\\s*2\\s*=", line, ignore.case = TRUE)) {
            slope <- as.numeric(gsub(".*=\\s*", "", line))
        } else if (grepl("^energy\\s*offset\\s*2\\s*=", line, ignore.case = TRUE)) {
            offset <- as.numeric(gsub(".*=\\s*", "", line))
        }
    }

    list(slope = slope, offset = offset)
}

# Parse the tab-separated SPE header line into a list of E0 (keV offset), E1 (keV/channel), livetime and the channel count.
parseSPEHeader <- function(filepath) {
    # Read first line which contains tab-separated header
    header_line <- readLines(filepath, n = 1, warn = FALSE)
    header_parts <- strsplit(header_line, "\t")[[1]]

    # Parse key-value pairs from header
    result <- list(E0 = 0, E1 = 1, livetime = 1, n_channels = 2048)

    i <- 1
    while (i < length(header_parts)) {
        key <- trimws(header_parts[i])
        if (i + 1 <= length(header_parts)) {
            value <- trimws(header_parts[i + 1])

            if (key == "E0") {
                result$E0 <- as.numeric(value)
            } else if (key == "E1") {
                result$E1 <- as.numeric(value)
            } else if (key == "livetime") {
                result$livetime <- as.numeric(value)
            } else if (key == "number_mca_channels") {
                result$n_channels <- as.integer(as.numeric(value))
            }
        }
        i <- i + 1
    }

    result
}

# Native SPE file reader - reads Itrax SPE files without itraxR dependency
readSPEData <- function(filepath, filename = NULL, dfl_path = NULL, use_native_calibration = TRUE) {
    if (is.null(filename)) {
        filename <- basename(filepath)
    }
    filename <- make.names(gsub("\\.spe$", "", filename, ignore.case = TRUE))

    # Parse header for metadata
    header <- parseSPEHeader(filepath)
    livetime <- header$livetime
    if (is.na(livetime) || livetime <= 0) livetime <- 1

    # Get energy calibration - prefer DFL file if provided, otherwise use SPE header values
    dfl_params <- parseDFLFile(dfl_path)
    if (!is.null(dfl_params$slope) && !is.na(dfl_params$slope)) {
        slope <- dfl_params$slope
        offset <- if (!is.null(dfl_params$offset) && !is.na(dfl_params$offset)) dfl_params$offset else 0
    } else {
        # Use SPE header values (E0 = offset, E1 = slope in keV/channel)
        slope <- header$E1
        offset <- header$E0
    }

    # Spectral data follows the header line as tab-separated channel and counts.
    all_lines <- readLines(filepath, warn = FALSE)

    # Skip header line, parse data lines
    data_lines <- all_lines[-1]

    # Parse channel and counts
    parsed <- lapply(data_lines, function(line) {
        parts <- strsplit(trimws(line), "\t")[[1]]
        if (length(parts) >= 2) {
            channel <- as.numeric(parts[1])
            counts <- as.numeric(parts[2])
            return(c(channel, counts))
        }
        return(c(NA, NA))
    })

    parsed_matrix <- do.call(rbind, parsed)
    channels <- parsed_matrix[, 1]
    counts <- parsed_matrix[, 2]

    # Remove any NA values
    valid <- !is.na(channels) & !is.na(counts)
    channels <- channels[valid]
    counts <- counts[valid]

    # Energy = offset + slope * (channel - 1), treating the file's channel numbers as 1-based; without native calibration Energy is the channel number.
    energy <- if (use_native_calibration == TRUE) {
        offset + slope * (channels - 1)
    } else {
        channels
    }

    # Calculate CPS (counts per second)
    cps <- counts / livetime

    # Create result data frame
    n_channels <- length(energy)
    filename_vector <- rep(filename, n_channels)

    results <- data.frame(
        Energy = energy,
        CPS = cps,
        Spectrum = filename_vector,
        stringsAsFactors = FALSE
    )

    return(results)
}

# Process multiple SPE files
readSPEProcess <- function(inFile = NULL, inEn = NULL, use_native_calibration = TRUE) {
    if (is.null(inFile)) return(NULL)

    n.seq <- seq_len(nrow(inFile))

    # DFL path (can be NULL - will use SPE header calibration)
    dfl_path <- if (!is.null(inEn) && !is.null(inEn$datapath)) inEn$datapath else NULL

    data.list <- pblapply(n.seq, function(x) {
        tryCatch(
            readSPEData(
                filepath = inFile[x, "datapath"],
                filename = inFile[x, "name"],
                dfl_path = dfl_path,
                use_native_calibration = use_native_calibration
            ),
            error = function(e) {
                warning(sprintf("Failed to read SPE file %s: %s", inFile[x, "name"], e$message))
                NULL
            }
        )
    })

    # Remove NULL entries (failed reads)
    data.list <- Filter(Negate(is.null), data.list)

    if (length(data.list) == 0) {
        warning("No SPE files were successfully read")
        return(NULL)
    }

    data <- as.data.frame(data.table::rbindlist(data.list, use.names = TRUE, fill = TRUE), stringsAsFactors = FALSE)

    return(data)
}

# Spectra saved as R objects (.RData / .rda from save(), .rds from saveRDS())

# All R objects in one file as a named list: a saveRDS() file gives one object named after the file, and a save() file's objects are loaded into a private environment, never the session.
readRObjects <- function(filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    obj <- tryCatch(readRDS(filepath), error=function(e) NULL)
    if(!is.null(obj)) return(setNames(list(obj), sub("[.](rdata|rda|rds)$", "", filename, ignore.case=TRUE)))
    env <- new.env(parent=emptyenv())
    nms <- tryCatch(load(filepath, envir=env), error=function(e)
        stop("not an R data file (neither readRDS nor load could read it): ", filename))
    mget(nms, envir=env)
}

# Coerce one R object to CloudCal's long spectra frame (Energy, CPS, Spectrum). Accepted shapes:
# - a long frame: Energy (or energy_kev / keV) and CPS (or Counts / Intensity / value), with an optional Spectrum / Sample / .path / variable id column
# - a wide frame: an Energy column plus one numeric column per spectrum
# - an xrftools spectra tibble: a .spectra list-column of energy_kev / cps tibbles, ids from .path or Spectrum
# - a plain list of these: a saved calibration (.quant) or deconvolution result gives its $Spectra, otherwise each element is read with its list name as the Spectrum id
# `id` names a spectrum that has no Spectrum column of its own; intensities are taken as-is, since CloudCal expects CPS.
spectraFrameFromRObject <- function(obj, id="Spectrum", depth=0){
    if(is.null(obj) || depth > 3) return(NULL)
    find_col <- function(nms, candidates){
        i <- match(tolower(candidates), tolower(nms)); i <- i[!is.na(i)]
        if(length(i)) nms[i[1]] else NULL
    }
    bind <- function(parts){
        parts <- Filter(Negate(is.null), parts)
        if(length(parts)) as.data.frame(data.table::rbindlist(parts, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE) else NULL
    }
    if(is.matrix(obj)) obj <- as.data.frame(obj, stringsAsFactors=FALSE)
    if(is.data.frame(obj)){
        nms <- names(obj)
        if(".spectra" %in% nms && is.list(obj[[".spectra"]])){
            ids <- if(".path" %in% nms) basename(as.character(obj[[".path"]]))
                   else if("Spectrum" %in% nms) as.character(obj[["Spectrum"]])
                   else paste0(id, "_", seq_len(nrow(obj)))
            return(bind(lapply(seq_len(nrow(obj)), function(k)
                spectraFrameFromRObject(as.data.frame(obj[[".spectra"]][[k]]), id=ids[k], depth=depth+1))))
        }
        e_col <- find_col(nms, c("Energy", "energy_kev", "keV"))
        if(is.null(e_col)) return(NULL)
        y_col <- find_col(nms, c("CPS", "Counts", "Intensity", "value"))
        if(!is.null(y_col)){
            s_col <- find_col(nms, c("Spectrum", "Sample", ".path", "variable"))
            return(data.frame(Energy=as.numeric(obj[[e_col]]), CPS=as.numeric(obj[[y_col]]),
                              Spectrum=if(is.null(s_col)) id else as.character(obj[[s_col]]), stringsAsFactors=FALSE))
        }
        spec_cols <- setdiff(nms[vapply(obj, is.numeric, logical(1))], e_col)
        if(!length(spec_cols)) return(NULL)
        return(data.frame(Energy=rep(as.numeric(obj[[e_col]]), length(spec_cols)),
                          CPS=unlist(lapply(spec_cols, function(k) as.numeric(obj[[k]])), use.names=FALSE),
                          Spectrum=rep(spec_cols, each=nrow(obj)), stringsAsFactors=FALSE))
    }
    # Plain lists only: classed lists (lm fits, energy-calibration models, ...) are not spectra.
    if(is.list(obj) && identical(class(obj), "list")){
        if(!is.null(obj[["Spectra"]])){
            sp <- spectraFrameFromRObject(obj[["Spectra"]], id=id, depth=depth+1)
            if(!is.null(sp)) return(sp)
        }
        nms <- names(obj)
        if(is.null(nms)) nms <- rep("", length(obj))
        nms[!nzchar(nms)] <- paste0(id, "_", which(!nzchar(nms)))
        return(bind(lapply(seq_along(obj), function(k) spectraFrameFromRObject(obj[[k]], id=nms[k], depth=depth+1))))
    }
    NULL
}

readRDataSpectra <- function(filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    objs <- readRObjects(filepath, filename)
    # A lone object is named after the file, so a single unlabelled spectrum takes the file name like other formats.
    data <- spectraFrameFromRObject(if(length(objs) == 1) objs[[1]] else objs,
                                    id=sub("[.](rdata|rda|rds)$", "", filename, ignore.case=TRUE))
    if(is.null(data) || !nrow(data))
        stop("no spectra found in ", filename, ": expected Energy + CPS columns, a wide frame with an Energy column, ",
             "an xrftools spectra tibble, or a list of these")
    data <- data[is.finite(data$Energy) & is.finite(data$CPS), c("Energy", "CPS", "Spectrum"), drop=FALSE]
    spec <- as.character(data$Spectrum); u <- unique(spec)
    data$Spectrum <- make.names(u)[match(spec, u)]
    data
}

# use_native_calibration = FALSE replaces Energy with each spectrum's channel index (1..n in energy order), as the other readers do, so a saved manual or peak-fit energy calibration can be re-applied.
readRDataProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){
    if(is.null(inFile)) return(NULL)
    data.list <- pblapply(seq_len(nrow(inFile)), function(x)
        tryCatch(readRDataSpectra(filepath=inFile[x, "datapath"], filename=inFile[x, "name"]),
                 error=function(e){ warning(sprintf("Failed to read R data file %s: %s", inFile[x, "name"], conditionMessage(e))); NULL }))
    # Spectrum ids come from inside the objects, so two files can share one; prefix a repeated id with its file name so binding does not merge two spectra.
    seen <- character(0)
    for(x in seq_along(data.list)){
        d <- data.list[[x]]
        if(is.null(d)) next
        clash <- unique(d$Spectrum[d$Spectrum %in% seen])
        if(length(clash)){
            base <- sub("[.](rdata|rda|rds)$", "", inFile[x, "name"], ignore.case=TRUE)
            hit <- d$Spectrum %in% clash
            d$Spectrum[hit] <- make.names(paste0(base, "_", d$Spectrum[hit]))
            data.list[[x]] <- d
        }
        seen <- union(seen, unique(d$Spectrum))
    }
    data.list <- Filter(Negate(is.null), data.list)
    if(!length(data.list)) return(NULL)
    data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
    if(!isTRUE(use_native_calibration)){
        data <- data[order(match(data$Spectrum, unique(data$Spectrum)), data$Energy), , drop=FALSE]
        data$Energy <- as.numeric(ave(seq_along(data$Energy), data$Spectrum, FUN=seq_along))
        rownames(data) <- NULL
    }
    if(gainshiftvalue>0){
        data$Energy <- data$Energy + gainshiftvalue
    }
    data
}

# Metadata stored with R-object spectra (LiveTime enables E1 deconvolution): a saved calibration's $SpectraMetadata, a metadata frame (Spectrum + LiveTime, no Energy), or per-spectrum columns such as LiveTime and eVCh on a long spectra frame; NULL when there is none.
rdataFrameMetadata <- function(filepath, filename=NULL){
    if(is.null(filename)) filename <- basename(filepath)
    objs <- readRObjects(filepath, filename)
    md <- NULL
    for(o in objs){
        cand <- if(is.list(o) && identical(class(o), "list") && is.data.frame(o[["SpectraMetadata"]])) o[["SpectraMetadata"]]
                else if(is.data.frame(o) && all(c("Spectrum", "LiveTime") %in% names(o)) && !("Energy" %in% names(o))) o
                else if(is.data.frame(o) && all(c("Spectrum", "Energy", "LiveTime") %in% names(o))){
                    keep <- intersect(c("Spectrum", "LiveTime", "eVCh", "TubeVoltage", "TubeAnode", "DetectorType"), names(o))
                    unique(o[, keep, drop=FALSE])
                } else NULL
        if(!is.null(cand)){ md <- as.data.frame(cand, stringsAsFactors=FALSE); break }
    }
    if(is.null(md) || !("Spectrum" %in% names(md))) return(NULL)
    md$Spectrum <- make.names(as.character(md$Spectrum))
    md
}

readMCAData4096 <- function(filepath, filename=NULL, full=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]mca$", "", filename))
    filename.vector <- rep(filename, 4096)
    
    if(is.null(full)){
        full <- read.csv(filepath, row.names=NULL)
    }
    
    chan.1.a.pre <- as.numeric(unlist(strsplit(gsub("# Calibration1: ", "", full[13,1]), " ")))
    chan.1.b.pre <- as.numeric(full[13,2])
    chan.2.a.pre <- as.numeric(unlist(strsplit(gsub("# Calibration2: ", "", full[14,1]), " ")))
    chan.2.b.pre <- as.numeric(full[14,2])

    
    chan.1 <- chan.1.a.pre[1]
    energy.1 <- chan.1.a.pre[2] + chan.1.b.pre/(10^nchar(chan.1.b.pre))
    chan.2 <- chan.2.a.pre[1]
    energy.2 <- chan.2.a.pre[2] + chan.2.b.pre/(10^nchar(chan.2.b.pre))
    
    channels <- c(chan.1, chan.2)
    energies <- c(energy.1, energy.2)
    
    energy.cal <- lm(energies~channels)
    
    time.1 <- as.numeric(gsub("# Live time: ", "", full[10,1], " "))
    time.2 <- as.numeric(full[10,2])
    time <- time.1 + time.2/(10^nchar(time.2))
    
    cps <- as.numeric(full[17:4112, 1])/time
    newdata <- as.data.frame(seq(1, 4096, 1), stringsAsFactors=FALSE)
    colnames(newdata) <- "channels"
    energy <- if(use_native_calibration==TRUE){
        as.vector(predict.lm(energy.cal, newdata=newdata))
    } else if(use_native_calibration==FALSE){
        seq(1, 4096, 1)
    }
    energy2 <- newdata[,1]*summary(energy.cal)$coef[2]
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
}
readMCAData4096 <- cmpfun(readMCAData4096)

readPMCAData4096 <- function(filepath, filename=NULL, full=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]mca$", "", filename))
    filename.vector <- rep(filename, 4096)
    
    if(is.null(full)){
        full <- read.csv(filepath, row.names=NULL)
    }
    
    if("LABEL - keV" %in% full[,1]){
        chan.a <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+1,], " ")[[1]])
        chan.b <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+2,], " ")[[1]])
    
        chan.1 <- chan.a[1]
        energy.1 <- chan.a[2]
        chan.2 <- chan.b[1]
        energy.2 <- chan.b[2]
    
        channels <- c(chan.1, chan.2)
        energies <- c(energy.1, energy.2)
    
        energy.cal <- lm(energies~channels)
    }
    
    time <- remove_na(as.numeric(strsplit(full[find_row_with_string(full, "LIVE_TIME"),], " ")[[1]]))
    if(length(time)==0 || !is.finite(time[1]) || time[1]==0){
        time <- remove_na(as.numeric(strsplit(full[find_row_with_string(full, "REAL_TIME"),], " ")[[1]]))
    }
    # Both times zero/absent (aborted acquisition): keep raw counts rather than Inf CPS.
    time <- time[is.finite(time)][1]; if(is.na(time) || time <= 0) time <- 1

    cps <- as.numeric(full[(find_row_with_string(full, "<<DATA>>")+1):(find_row_with_string(full, "<<END>>")-1), 1])/time
    newdata <- as.data.frame(seq(1, length(cps), 1), stringsAsFactors=FALSE)
    colnames(newdata) <- "channels"
    if("LABEL - keV" %in% full[,1]){
        energy <- if(use_native_calibration==TRUE){
            as.vector(predict.lm(energy.cal, newdata=newdata))
        } else if(use_native_calibration==FALSE){
            seq(1, length(cps), 1)
        }
    } else {
        energy <- seq(1, length(cps), 1)
    }
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
}
readPMCAData4096 <- cmpfun(readPMCAData4096)

readMinalyzeData4096 <- function(filepath, filename=NULL, full=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]mca$", "", filename))
    filename.vector <- rep(filename, 4096)
    
    if(is.null(full)){
        full <- read.csv(filepath, row.names=NULL)
    }
    
    chan.a <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+1,], " ")[[1]])
    chan.b <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+2,], " ")[[1]])
    
    chan.1 <- chan.a[1]
    energy.1 <- chan.a[2]
    chan.2 <- chan.b[1]
    energy.2 <- chan.b[2]
    
    channels <- c(chan.1, chan.2)
    energies <- c(energy.1, energy.2)
    
    energy.cal <- lm(energies~channels)
    
    time <- remove_na(as.numeric(strsplit(full[find_row_with_string(full, "LIVE_TIME"),], " ")[[1]]))
    
    cps <- as.numeric(full[(find_row_with_string(full, "<<DATA>>")+1):(find_row_with_string(full, "<<END>>")-1), 1])/time
    newdata <- as.data.frame(seq(1, length(cps), 1), stringsAsFactors=FALSE)
    colnames(newdata) <- "channels"
    energy <- if(use_native_calibration==TRUE){
        as.vector(predict.lm(energy.cal, newdata=newdata))
    } else if(use_native_calibration==FALSE){
        seq(1, length(cps), 1)
    }
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
}
readMinalyzeData4096 <- cmpfun(readMinalyzeData4096)

readMCAData2048 <- function(filepath, filename, full=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]mca$", "", filename))
    filename.vector <- rep(filename, 2048)
    
    if(is.null(full)){
        full <- read.csv(filepath, row.names=NULL)
    }
    
    evch <- as.numeric(strsplit(full[2,1], " = ")[[1]][2])/1000
    evch_intercept <- as.numeric(strsplit(full[3,1], " = ")[[1]][2])/1000

    time <- as.numeric(strsplit(full[4,1], " = ")[[1]][2])

    cps <- as.numeric(full[13:nrow(full), 1])/time
    energy <- if(use_native_calibration==TRUE){
        seq(1, 2048, 1)*evch + evch_intercept
    } else if(use_native_calibration==FALSE){
        seq(1, 2048, 1)
    }
    spectra.frame <- data.frame(Energy=as.numeric(energy), CPS=as.numeric(cps), Spectrum=as.character(filename.vector), stringsAsFactors=FALSE)
    return(spectra.frame)
    
}
readMCAData2048 <- cmpfun(readMCAData2048)

readPMCAData2048 <- function(filepath, filename=NULL, full=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]mca$", "", filename))
    filename.vector <- rep(filename, 2048)
    
    if(is.null(full)){
        full <- read.csv(filepath, row.names=NULL)
    }
    
    if("LABEL - keV" %in% full[,1]){
        chan.a <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+1,], " ")[[1]])
        chan.b <- as.numeric(strsplit(full[find_row_with_string(full, "LABEL - keV")+2,], " ")[[1]])
    
        chan.1 <- chan.a[1]
        energy.1 <- chan.a[2]
        chan.2 <- chan.b[1]
        energy.2 <- chan.b[2]
    
        channels <- c(chan.1, chan.2)
        energies <- c(energy.1, energy.2)
    
        energy.cal <- lm(energies~channels)
    }
    
    time <- remove_na(as.numeric(strsplit(full[find_row_with_string(full, "LIVE_TIME"),], " ")[[1]]))
    if(length(time)==0 || !is.finite(time[1]) || time[1]==0){
        time <- remove_na(as.numeric(strsplit(full[find_row_with_string(full, "REAL_TIME"),], " ")[[1]]))
    }
    # Both times zero/absent (aborted acquisition): keep raw counts rather than Inf CPS.
    time <- time[is.finite(time)][1]; if(is.na(time) || time <= 0) time <- 1

    cps <- as.numeric(full[(find_row_with_string(full, "<<DATA>>")+1):(find_row_with_string(full, "<<END>>")-1), 1])/time
    newdata <- as.data.frame(seq(1, length(cps), 1), stringsAsFactors=FALSE)
    colnames(newdata) <- "channels"
    if("LABEL - keV" %in% full[,1]){
        energy <- if(use_native_calibration==TRUE){
            as.vector(predict.lm(energy.cal, newdata=newdata))
        } else if(use_native_calibration==FALSE){
            seq(1, length(cps), 1)
        }
    } else {
        energy <- seq(1, length(cps), 1)
    }
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
}
readPMCAData2048 <- cmpfun(readPMCAData2048)

readMCAData <- function(filepath, filename=NULL, use_native_calibration=TRUE){
    full <- read.csv(filepath, row.names=NULL)

    spectra.frame <- if(nrow(full)<=3000){
        tryCatch(readMCAData2048(filepath=filepath, filename=filename, full=full, use_native_calibration=use_native_calibration), error=function(e) readPMCAData2048(filepath=filepath, filename=filename, full=full, use_native_calibration=use_native_calibration))
    } else if(nrow(full)>3000){
        if(colnames(full)[1]=="X..PMCA.SPECTRUM.."){
            if("DESCRIPTION - #This file is generated by MinalyzerCS" %in% full[,1]){
            readMinalyzeData4096(filepath=filepath, filename=filename, full=full, use_native_calibration=use_native_calibration)
            } else {
                readPMCAData4096(filepath=filepath, filename=filename, full=full, use_native_calibration=use_native_calibration)
            }
        } else {
            readMCAData4096(filepath=filepath, filename=filename, full=full, use_native_calibration=use_native_calibration)
        }
    }
    
    return(spectra.frame)
    
}
readMCAData <- cmpfun(readMCAData)

readMCAProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){
    
        if (is.null(inFile)) return(NULL)
        
        n <- length(inFile$datapath)
        names <- inFile$name
        
        n.seq <- seq(1, nrow(inFile), 1)
        
        data.list <- pblapply(n.seq, function(x) readMCAData(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], use_native_calibration=use_native_calibration))

        data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
            
    if(gainshiftvalue>0){
        data$Energy <- data$Energy + gainshiftvalue
    }
    return(data)
}

readSPXData <- function(filepath, filename=NULL, use_native_calibration=TRUE){
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]spx$", "", filename))
    
    xmlfile <- xmlTreeParse(filepath)
    xmllist <- xmlToList(xmlfile)
    channels.pre <- xmllist[["ClassInstance"]][["Channels"]][[1]]
    counts <- as.numeric(strsplit(channels.pre, ",", )[[1]])
    filename.vector <- rep(filename, length(counts))
    # Bruker writes the calibration with the acquiring PC's decimal separator, so a decimal comma is converted to a point.
    intercept <- as.numeric(sub(",", ".", xmllist[["ClassInstance"]][["ClassInstance"]][["CalibAbs"]], fixed=TRUE))
    slope <- as.numeric(sub(",", ".", xmllist[["ClassInstance"]][["ClassInstance"]][["CalibLin"]], fixed=TRUE))
    # Live time (else real time), in ms, is looked up by name because the hardware header's position varies between Artax/Esprit versions; a spectrum with neither keeps raw counts.
    header <- unlist(xmllist[[2]][["TRTHeaderedClass"]])
    header_time <- function(key) suppressWarnings(as.numeric(header[grepl(paste0("(^|[.])", key, "$"), names(header))][1]))/1000
    time <- header_time("LifeTime")
    if(!is.finite(time) || time <= 0) time <- header_time("RealTime")
    if(!is.finite(time) || time <= 0) time <- 1
    
    cps <- counts/time
    # Bruker channels are 0-based: CalibAbs is the energy of the first channel.
    energy <- if(use_native_calibration==TRUE){
        seq(0, length(counts)-1, 1)*slope+intercept
    } else if(use_native_calibration==FALSE){
        seq(1, length(counts), 1)
    }
    
    spectra.frame <- data.frame(energy, cps, filename.vector, stringsAsFactors=FALSE)
    colnames(spectra.frame) <- c("Energy", "CPS", "Spectrum")
    return(spectra.frame)
    
}
readSPXData <- cmpfun(readSPXData)

readSPXProcess <- function(inFile=NULL, gainshiftvalue=0, use_native_calibration=TRUE){
    
        if (is.null(inFile)) return(NULL)
        
        n <- length(inFile$datapath)
        names <- inFile$name
        
        n.seq <- seq(1, nrow(inFile), 1)
        
        data.list <- pblapply(n.seq, function(x) readSPXData(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], use_native_calibration=use_native_calibration))
        data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
            
    if(gainshiftvalue>0){
        data$Energy <- data$Energy + gainshiftvalue
    }
    return(data)
}

readPDZ25DataExpiremental <- function(filepath, filename, use_native_calibration=TRUE){
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    filename.vector <- rep(filename, 2048)
    
    nbrOfRecords <- 3000
    integers <- int_to_unit(readBin(con=filepath, what= "int", n=3000, endian="little"))
    floats <- readBin(con=filepath, what="float", size=4, n=nbrOfRecords, endian="little")
    integer.sub <- integers[124:2171]

    sequence <- seq(1, length(integer.sub), 1)

    time.est <- integers[144]/10

        channels <- sequence
        energy <- if(use_native_calibration==TRUE){
            sequence*.02
        } else if(use_native_calibration==FALSE){
            sequence
        }
        counts <- integer.sub/(integers[144]/10)
        
        unfold(data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE))

}
readPDZ25DataExpiremental <- cmpfun(readPDZ25DataExpiremental)


readPDZ24DataExpiremental <- function(filepath, filename, use_native_calibration=TRUE){
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    filename.vector <- rep(filename, 2048)
    
    nbrOfRecords <- 3000
    integers <- int_to_unit(readBin(con=filepath, what= "int", n=3000, endian="little"))
    floats <- readBin(con=filepath, what="float", size=4, n=nbrOfRecords, endian="little")
    integer.sub <- integers[90:2137]
    sequence <- seq(1, length(integer.sub), 1)
    
    time.est <- integer.sub[21]
    
    channels <- sequence
    energy <- if(use_native_calibration==TRUE){
        sequence*.02
    } else if(use_native_calibration==FALSE){
        sequence
    }    
    counts <- integer.sub/(integer.sub[21]/10)
    
    unfold(data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE))
    
}
readPDZ24DataExpiremental <- cmpfun(readPDZ24DataExpiremental)


#Rcpp::sourceCpp("pdz.cpp")

readPDZ25Data <- function(filepath, filename=NULL, pdzprep=TRUE, use_native_calibration=TRUE){
    
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    
    integers <- as.vector(readPDZ25(filepath))
    
    sequence <- seq(1, length(integers), 1)
    filename.vector <- rep(filename, length(integers))

    time.est <- integers[21]
    
    evch <- if(pdzprep==TRUE){
        as.numeric(readPDZ25eVCH(filepath))/1000
    } else if(pdzprep==FALSE){
        0.02
    }

    channels <- sequence
    energy <- if(use_native_calibration==TRUE){
        sequence*evch
    } else if(use_native_calibration==FALSE){
        sequence
    }
    counts <- if(pdzprep==TRUE){
        integers/as.numeric(readPDZ25LiveTime(filepath))
    } else if(pdzprep==FALSE){
        integers/(integers[21]/10)
    }
    result <- data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE)
    
    final_result <-  if(sum(result$CPS)==0){
        NULL
    } else {
        result
    }
    
    return(result)
    
}
readPDZ25Data <- cmpfun(readPDZ25Data)


readPDZ25DataManual <- function(filepath, filename=NULL, binaryshift, pdzprep=TRUE, use_native_calibration=TRUE){
    
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    
    nbrOfRecords <- 2048
    integers <- as.vector(readPDZ25(filepath))
    
    sequence <- seq(1, length(integers), 1)
    filename.vector <- rep(filename, length(integers))

    time.est <- integers[21]
    
    evch <- if(pdzprep==TRUE){
        readPDZ25eVCH(filepath)/1000
    } else if(pdzprep==FALSE){
        0.02
    }
    
    channels <- sequence
    energy <- if(use_native_calibration==TRUE){
        sequence*evch
    } else if(use_native_calibration==FALSE){
        sequence
    }
    counts <- if(pdzprep==TRUE){
        integers/readPDZ25LiveTime(filepath)
    } else if(pdzprep==FALSE){
        integers/(integers[21]/10)
    }
    data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE)
    
}
readPDZ25DataManual <- cmpfun(readPDZ25DataManual)


readPDZ24Data<- function(filepath, filename=NULL, pdzprep=TRUE, use_native_calibration=TRUE){
    
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    filename.vector <- rep(filename, 2048)
    
    nbrOfRecords <- 2048
    integers <- readPDZ24(filepath)
    sequence <- seq(1, length(integers), 1)
    
    time.est <- integers[21]
    
    evch <- if(pdzprep==TRUE){
        readPDZ24DoubleFetch(filepath, 50)/1000
    } else if(pdzprep==FALSE){
        0.02
    }
    
    channels <- sequence
    energy <- if(use_native_calibration==TRUE){
        sequence*evch
    } else if(use_native_calibration==FALSE){
        sequence
    }
    counts <- if(pdzprep==TRUE){
        integers/as.numeric(readPDZ24FloatFetch(filepath, 354))
    } else if(pdzprep==FALSE){
        integers/(integers[21]/10)
    }
    
    result <- data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE)
    result$CPS[result$Energy < 0.6] <- 0
    #final_result <-  if(sum(result$CPS)==0){
    #     NULL
    # } else {
    #     result
    # }
     
     return(result)
    
}
readPDZ24Data <- cmpfun(readPDZ24Data)

readPDZManualData <- function(filepath, filename=NULL, pdzprep=TRUE, use_native_calibration=TRUE, start=362, size=2020){
    
    if(is.null(filename)){
        filename <- basename(filepath)
    }
    
    filename <- make.names(sub("[.]pdz$", "", filename))
    filename.vector <- rep(filename, 2020)
    
    nbrOfRecords <- 2020
    integers <- readPDZManual(filepath, start=start, size=size)
    sequence <- seq(1, length(integers), 1)
    
    time.est <- integers[21]
    
    evch <- if(pdzprep==TRUE){
        readPDZ24DoubleFetch(filepath, 50)/1000
    } else if(pdzprep==FALSE){
        0.02
    }
    
    channels <- sequence
    energy <- if(use_native_calibration==TRUE){
        sequence*evch
    } else if(use_native_calibration==FALSE){
        sequence
    }
    counts <- if(pdzprep==TRUE){
        integers/as.numeric(readPDZ24FloatFetch(filepath, 354))
    } else if(pdzprep==FALSE){
        integers/(integers[21]/10)
    }
    
    result <- data.frame(Energy=energy, CPS=counts, Spectrum=filename.vector, stringsAsFactors=FALSE)
    result$CPS[result$Energy < 0.6] <- 0
    
    #final_result <-  if(sum(result$CPS)==0){
    #     NULL
    # } else {
    #     result
    # }
     
     return(result)
    
}
readPDZManualData <- cmpfun(readPDZManualData)

readPDZDataUniversal <- function(filepath, filename=NULL, pdzprep=TRUE, use_native_calibration=TRUE, chosen_beam=NULL) {
    # Read any PDZ file (single, dual or multi-spectrum) with rPDZ::getPDZDataFrames into one data.frame of Energy, CPS and Spectrum.
    # chosen_beam: NULL for all spectra, or "1", "2", etc. for one beam.

    if(is.null(filename)){
        filename <- basename(filepath)
    }
    filename <- make.names(sub("[.]pdz$", "", filename, ignore.case=TRUE))

    # Get all spectra from the file (returns list of data.frames with Energy, CPS)
    spectra_list <- getPDZDataFrames(filepath)
    num_spectra <- length(spectra_list)

    # Determine which spectra to process
    if(!is.null(chosen_beam) && chosen_beam != "") {
        beam_idx <- as.integer(chosen_beam)
        if(is.na(beam_idx) || beam_idx < 1 || beam_idx > num_spectra) {
            beam_idx <- 1  # Default to first spectrum if invalid
        }
        indices_to_process <- beam_idx
    } else {
        indices_to_process <- seq_along(spectra_list)
    }

    # Process selected spectrum/spectra
    result_list <- lapply(indices_to_process, function(i) {
        spec_df <- spectra_list[[i]]

        # Handle use_native_calibration option
        energy <- if(use_native_calibration == TRUE) {
            spec_df$Energy
        } else {
            seq(1, nrow(spec_df), 1)  # Just channel numbers
        }

        # getPDZDataFrames already returns CPS (counts/livetime), so pdzprep is kept for compatibility but has no effect.
        cps <- spec_df$CPS

        # Create spectrum name (add suffix for multi-spectrum files when showing all)
        spec_name <- if(num_spectra > 1 && is.null(chosen_beam)) {
            paste0(filename, "_", i)
        } else {
            filename
        }

        data.frame(
            Energy = energy,
            CPS = cps,
            Spectrum = rep(spec_name, length(energy)),
            stringsAsFactors = FALSE
        )
    })

    # Combine all spectra into one data.frame
    result <- do.call(rbind, result_list)

    # Filter low energy noise (same as original functions)
    result$CPS[result$Energy < 0.6] <- 0

    return(result)
}
readPDZDataUniversal <- cmpfun(readPDZDataUniversal)

readPDZData <- function(filepath, filename=NULL, pdzprep=TRUE, use_native_calibration=TRUE, chosen_beam=NULL) {
    # All PDZ files go through readPDZDataUniversal, which handles single- and multi-spectrum files.
    readPDZDataUniversal(filepath, filename=filename, pdzprep=pdzprep, use_native_calibration=use_native_calibration, chosen_beam=chosen_beam)
}
readPDZData <- cmpfun(readPDZData)

singleFileLoader <- function(filepath, filetype=NULL, pdzprep=TRUE, use_native_calibration=TRUE){
                if(is.null(filetype)){
                    filetype <- get_filetype(filepath)
                }
                data <- if(filetype=="CSV"){
                    csvFrame(filepath=filepath, use_native_calibration=use_native_calibration)
                } else if(filetype=="Aggregate CSV File"){
                    importCSVFrameBasic(filepath=filepath)
                } else if(filetype=="TXT"){
                    readTXTData(filepath=filepath, use_native_calibration=use_native_calibration)
                } else if(filetype=="Net"){
                    read_csv_net(filepath=filepath)
                } else if(filetype=="Elio"){
                    readSPTData(filepath=filepath, filename=basename(filepath), use_native_calibration=use_native_calibration)
                }  else if(filetype=="MCA"){
                    readMCAData(filepath=filepath, use_native_calibration=use_native_calibration)
                }  else if(filetype=="SPX"){
                    readSPXData(filepath=filepath, use_native_calibration=use_native_calibration)
                }  else if(filetype=="PDZ"){
                    readPDZData(filepath=filepath, pdzprep=pdzprep, use_native_calibration=use_native_calibration)
                }
                
                
                data <- data[complete.cases(data),]
                data
        }

multipleFileLoader <- function(filepath, filetype=NULL, pdzprep=TRUE, allowParallel=FALSE, use_native_calibration=TRUE){
    data_list <- if(allowParallel==FALSE){
        lapply(filepath, function(x) tryCatch(singleFileLoader(filepath=x, filetype=filetype, pdzprep=pdzprep, use_native_calibration=use_native_calibration), error=function(e) NULL))
    } else if(allowParallel==TRUE){
        parallel::mclapply(filepath, function(x) tryCatch(singleFileLoader(filepath=x, filetype=filetype, pdzprep=pdzprep, use_native_calibration=use_native_calibration), error=function(e) NULL), mc.cores = as.integer(my.cores), mc.silent = TRUE)
    }

    data <- as.data.frame(data.table::rbindlist(data_list, use.names = T, fill = T))
    return(data)
}

multipleFileLoaderCommand <- function(filepath, filetype=NULL, pdzprep=TRUE, allowParallel=FALSE, use_native_calibration=TRUE, ev_ch=1, ev_offset=0){
    files <- list.files(path=filepath, ignore.case=TRUE, full.names=FALSE)
    data_list <- if(allowParallel==FALSE){
        lapply(files, function(x) tryCatch(singleFileLoader(filepath=paste0(filepath, x), filetype=filetype, pdzprep=pdzprep, use_native_calibration=use_native_calibration), error=function(e) NULL))
    } else if(allowParallel==TRUE){
        parallel::mclapply(files, function(x) tryCatch(singleFileLoader(filepath=paste0(filepath, x), filetype=filetype, pdzprep=pdzprep, use_native_calibration=use_native_calibration), error=function(e) NULL), mc.cores = as.integer(my.cores), mc.silent = TRUE)
    }

    data <- as.data.frame(data.table::rbindlist(data_list, use.names = T, fill = T))
    if (!use_native_calibration) {
        data$Energy <- (data$Energy * ev_ch + ev_offset) / 1000
    }
    return(data)
}

# Atomic number -> element symbol via fluorescence.lines, for PDZ filter fields that store the filter element as its Z; returns NA on any miss.
.z_to_symbol <- function(z){
    if(is.null(z) || length(z) != 1 || is.na(z) || !is.finite(z) || z <= 0) return(NA_character_)
    tab <- tryCatch(unique(fluorescence.lines[, c("AtomicNumber", "Symbol")]), error=function(e) NULL)
    if(is.null(tab)) return(NA_character_)
    sym <- tab$Symbol[match(as.integer(z), tab$AtomicNumber)]
    if(length(sym) == 1 && !is.na(sym)) as.character(sym) else NA_character_
}

readPDZMetadata <- function(filepath, filename=NULL) {
    # PDZ metadata from rPDZ::getPDZMetadata, one row per spectrum in the file.

    if(is.null(filename)){
        filename <- sub("[.]pdz$", "", basename(filepath))
    }
    filename <- make.names(filename, unique=FALSE)

    # Get comprehensive metadata from rPDZ
    meta <- getPDZMetadata(filepath)

    num_spectra <- meta$spectrum_count

    # File-level hardware: v25 PDZs record the anode, detector and geometry in a Record-1 block; older simple_v2 files do not, so anode and detector fall back to the Bruker handheld defaults (Rh, SDD).
    gnum <- function(v){ v <- suppressWarnings(as.numeric(v)); if(length(v)==1 && is.finite(v) && v > 0) v else NA_real_ }
    file_anode <- .z_to_symbol(gnum(meta$anode_z))
    if(is.na(file_anode)) file_anode <- deconvolution_instrument_anode("Bruker")     # Rh
    file_det <- deconvolution_detector_from_model(meta$detector_model)
    if(is.na(file_det)) file_det <- "SDD"
    file_incidence <- gnum(meta$sample_incidence_deg)                                 # sample incidence angle (deg)
    file_takeoff   <- gnum(meta$sample_takeoff_deg)                                   # detector take-off angle (deg)

    # Build data.frame with one row per spectrum
    result_list <- lapply(seq_len(num_spectra), function(i) {
        # Create spectrum name (add suffix for multi-spectrum files)
        spec_name <- if(num_spectra > 1) {
            paste0(filename, "_", i)
        } else {
            filename
        }

        # Per-spectrum metadata is in meta$spectra list (0-indexed in C++, but R list is 1-indexed)
        spec_meta <- meta$spectra[[i]]

        # Defensive scalar accessor: NA if a field is absent (rPDZ versions/format variants differ).
        g <- function(nm){ v <- spec_meta[[nm]]; if(is.null(v) || length(v) != 1 || is.na(v)) NA else v }
        # Build an xrftools-style "Sym thickness_um" filter token from a (Z, thickness) pair.
        mk_filter <- function(z_field, t_field){
            z <- g(z_field); t <- g(t_field)
            if(is.na(z) || is.na(t) || z <= 0 || t <= 0) return(NA_character_)
            sym <- .z_to_symbol(z)
            if(is.na(sym)) NA_character_ else paste(sym, signif(as.numeric(t), 4))
        }
        filters <- c(mk_filter("filter1_element","filter1_thickness_um"),
                     mk_filter("filter2_element","filter2_thickness_um"),
                     mk_filter("filter3_element","filter3_thickness_um"))
        filters <- filters[!is.na(filters)]

        data.frame(
            Spectrum = spec_name,
            FormatVersion = meta$format_version,
            SpectrumIndex = i,
            TotalSpectra = num_spectra,
            eVCh = meta$eVCh,
            LiveTime = spec_meta$live_time_s,
            RealTime = g("real_time_s"),
            DeadTimePct = g("dead_time_pct"),
            TubeVoltage = spec_meta$tube_voltage_kV,
            TubeCurrent = g("tube_current_uA"),
            # Anode, detector and geometry from the file's v25 Record-1 block, else the Bruker handheld defaults (Rh, SDD); they pre-fill the physics controls, which stay editable in the UI.
            TubeAnode = file_anode,
            DetectorType = file_det,
            IncidenceAngle = file_incidence,
            TakeoffAngle = file_takeoff,
            Vacuum = g("vacuum"),
            # primary beam filter for the (currently single-filter) tube model; full stack kept for later use
            TubeFilter = if(length(filters)) filters[1] else NA_character_,
            TubeFilterStack = if(length(filters)) paste(filters, collapse="; ") else NA_character_,
            stringsAsFactors = FALSE
        )
    })

    metadata <- do.call(rbind, result_list)
    return(metadata)
}
readPDZMetadata <- cmpfun(readPDZMetadata)

readPDZProcess <- function(inFile=NULL, gainshiftvalue=0, advanced=FALSE, binaryshift=100, pdzprep=TRUE, use_native_calibration=TRUE, chosen_beam=NULL){

        if (is.null(inFile)) return(NULL)

        n <- length(inFile$datapath)
        names <- inFile$name

        n.seq <- seq(1, nrow(inFile), 1)

        if(advanced==FALSE){
            data.list <- pblapply(n.seq, function(x) readPDZData(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], pdzprep=pdzprep, use_native_calibration=use_native_calibration, chosen_beam=chosen_beam))
            data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
        } else if(advanced==TRUE){
            data.list <- pblapply(n.seq, function(x) readPDZ25DataManual(filepath=inFile[x, "datapath"], filename=inFile[x, "name"], binaryshift=binaryshift, pdzprep=pdzprep, use_native_calibration=use_native_calibration))
            data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)
        }

   if(gainshiftvalue>0){
       data$Energy <- data$Energy + gainshiftvalue
   }
    return(data)
}

readPDZMetadataProcess <- function(inFile=NULL){
    
        if (is.null(inFile)) return(NULL)
        
        n <- length(inFile$datapath)
        names <- inFile$name
        
        n.seq <- seq(1, nrow(inFile), 1)
        
        data.list <- pblapply(n.seq, function(x) readPDZMetadata(filepath=inFile[x, "datapath"], filename=inFile[x, "name"]))
        data <- as.data.frame(data.table::rbindlist(data.list, use.names=TRUE, fill=TRUE), stringsAsFactors=FALSE)

    return(data)
}

narrowLineTable <- function(spectra, definition.table, elements, gaus_buffer=0.02, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- elementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
        #line.data
    #} else if(!is.null(not.line.data)){
        #merge(line.data, not.line.data, by="Spectrum")
    #}
   results <- elementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="gaussian", gaus_buffer=gaus_buffer, allowParallel=allowParallel)
   #for(i in elements){
       #if(any(is.na(results[[i]]))){
         # Replace NA/empty values with 0
         #results[[i]][is.na(results[[i]])] <- 0
       #}
   #}
   results
}

narrowLineTableFirst <- function(spectra, definition.table, elements, gaus_buffer=0.02, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- elementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
        #line.data
    #} else if(!is.null(not.line.data)){
        #merge(line.data, not.line.data, by="Spectrum")
    #}
   results <- elementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="first", gaus_buffer=gaus_buffer, allowParallel=allowParallel)
   #for(i in elements){
       #if(any(is.na(results[[i]]))){
         # Replace NA/empty values with 0
         #results[[i]][is.na(results[[i]])] <- 0
       #}
   #}
   results
}

narrowLineTableSecond <- function(spectra, definition.table, elements, gaus_buffer=0.02, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- elementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
        #line.data
    #} else if(!is.null(not.line.data)){
        #merge(line.data, not.line.data, by="Spectrum")
    #}
   results <- elementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="second", gaus_buffer=gaus_buffer, allowParallel=allowParallel)
   #for(i in elements){
       #if(any(is.na(results[[i]]))){
         # Replace NA/empty values with 0
         #results[[i]][is.na(results[[i]])] <- 0
       #}
   #}
   results
}

narrowLineTableSplit <- function(spectra, definition.table, elements, split_buffer=0.1, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- elementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
        #line.data
    #} else if(!is.null(not.line.data)){
        #merge(line.data, not.line.data, by="Spectrum")
    #}
   results <- elementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="split", split_buffer=split_buffer, allowParallel=allowParallel)
   #for(i in elements){
       #if(any(is.na(results[[i]]))){
         # Replace NA/empty values with 0
         #results[[i]][is.na(results[[i]])] <- 0
       #}
   #}
   results
}

wideLineTable <- function(spectra, definition.table, elements, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- wideElementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
    #    line.data
    #} else if(!is.null(not.line.data)){
    #    merge(line.data, not.line.data, by="Spectrum")
    #}
    
    results <- wideElementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="gaussian", allowParallel=allowParallel)
    #for(i in elements){
        #if(any(is.na(results[[i]]))){
          # Replace NA/empty values with 0
          #results[[i]][is.na(results[[i]])] <- 0
        #}
    #}
    results
}

wideLineTableSplit <- function(spectra, definition.table, elements, split_buffer=0.1, allowParallel=TRUE){
    
    #not.elements <- elements[!elements %in% spectralLines]
    #elements <- elements[elements %in% spectralLines]
    #line.data <- wideElementFrame(data=spectra, elements=elements)

    
    #definition.table <- definition.table[complete.cases(definition.table),]
    #not.line.data <- tryCatch(xrf_parse(range.table = definition.table, data=spectra), error=function(e) NULL)

    
    #if(is.null(not.line.data)){
    #    line.data
    #} else if(!is.null(not.line.data)){
    #    merge(line.data, not.line.data, by="Spectrum")
    #}
    
    results <- wideElementFrame(data=spectra, range.table=definition.table, elements=elements, calculation="split", buffer=split_buffer, allowParallel=allowParallel)
    #for(i in elements){
        #if(any(is.na(results[[i]]))){
          # Replace NA/empty values with 0
          #results[[i]][is.na(results[[i]])] <- 0
        #}
    #}
    results
}

# Calibration Loading
calConditionsTable <- function(cal.type=NULL, line.type=NULL, line.structure=NULL, gaus.buffer=NULL, split.buffer=NULL, deconvolution=NULL, decon.sigma=NULL, smooth.width=NULL, smooth.alpha=NULL, smooth.iter=NULL, snip.iter=NULL, compress=NULL, transformation=NULL, dependent.transformation=NULL, energy.range=NULL, norm.type=NULL, norm.min=NULL, norm.max=NULL, compton.type=NULL, lt.cross=NULL, lt.weight=NULL, foresttry=NULL, forestmetric=NULL, foresttrain=NULL, forestnumber=NULL, cvrepeats=NULL, foresttrees=NULL, neuralhiddenlayers=NULL, neuralhiddenunits=NULL, neuralweightdecay=NULL, neuralmaxiterations=NULL, xgbtype=NULL, treemethod=NULL, treedepth=NULL, droptree=NULL, skipdrop=NULL, xgbalpha=NULL, xgbgamma=NULL, xgbeta=NULL, xgblambda=NULL, xgbsubsample=NULL, xgbcolsample=NULL, xgbminchild=NULL, xgbmaxdeltastep=NULL, xgbscaleposweight=NULL, bartk=NULL, bartbeta=NULL, bartnu=NULL, svmc=NULL, svmdegree=NULL, svmscale=NULL, svmsigma=NULL, svmlength=NULL, plsncomp=NULL, cubistcommittees=NULL, cubistneighbors=NULL, glmnetalpha=NULL, glmnetlambda=NULL, marsprune=NULL, marsdegree=NULL, preprocess=NULL, bartalpha=NULL){
    
    cal.type <- if(is.null(cal.type)){
        1
    } else if(!is.null(cal.type)){
        cal.type
    }
    
    line.type <- if(is.null(line.type)){
        "Narrow"
    } else if(!is.null(line.type)){
        line.type
    }
    
    line.structure <- if(is.null(line.structure)){
        "gaussian"
    } else if(!is.null(line.structure)){
        line.structure
    }
    
    gaus.buffer <- if(is.null(gaus.buffer)){
        0.02
    } else if(!is.null(gaus.buffer)){
        gaus.buffer
    }
    
    split.buffer <- if(is.null(split.buffer)){
        0.1
    } else if(!is.null(split.buffer)){
        split.buffer
    }
    
    deconvolution <- if(is.null(deconvolution)){
        "None"
    } else if(!is.null(deconvolution)){
        deconvolution
    }
    
    smooth.width <- if(is.null(smooth.width)){
        5
    } else if(!is.null(smooth.width)){
        smooth.width
    }
    
    smooth.alpha <- if(is.null(smooth.alpha)){
        2.5
    } else if(!is.null(smooth.alpha)){
        smooth.alpha
    }
    
    decon.sigma <- if(is.null(decon.sigma)){
        0.07
    } else if(!is.null(decon.sigma)){
        decon.sigma
    }
    
    smooth.iter <- if(is.null(smooth.iter)){
        20
    } else if(!is.null(smooth.iter)){
        smooth.iter
    }
    
    snip.iter <- if(is.null(snip.iter)){
        20
    } else if(!is.null(snip.iter)){
        snip.iter
    }
    
    compress <- if(is.null(compress)){
        "100 eV"
    } else if(!is.null(compress)){
        compress
    }
    
    transformation <- if(is.null(transformation)){
        "None"
    } else if(!is.null(transformation)){
        transformation
    }
    
    dependent.transformation <- if(is.null(dependent.transformation)){
        "None"
    } else if(!is.null(dependent.transformation)){
        dependent.transformation
    }
    
    energy.range <- if(is.null(energy.range)){
        "0.7-37"
    } else if(!is.null(energy.range)){
        energy.range
    }
    
    norm.type <- if(is.null(norm.type)){
        2
    } else if(!is.null(norm.type)){
        norm.type
    }
    
    norm.min <- if(is.null(norm.min)){
        11
    } else if(!is.null(norm.min)){
        norm.min
    }
    
    norm.max <- if(is.null(norm.max)){
        11.1
    } else if(!is.null(norm.max)){
        norm.max
    }
    
    compton.type <- if(is.null(compton.type)){
        "Raw"
    } else if(!is.null(compton.type)){
        compton.type
    }

    lt.cross <- if(is.null(lt.cross)){
        "Additive"
    } else if(!is.null(lt.cross)){
        as.character(lt.cross)
    }

    lt.weight <- if(is.null(lt.weight)){
        "1961"
    } else if(!is.null(lt.weight)){
        as.character(lt.weight)
    }

    foresttry <- if(is.null(foresttry)){
        5
    } else if(!is.null(foresttry)){
        foresttry
    }

    forestmetric <- if(is.null(forestmetric)){
        "MAE"
    } else if(!is.null(forestmetric)){
        forestmetric
    }
    
    foresttrain <- if(is.null(foresttrain)){
        "boot"
    } else if(!is.null(foresttrain)){
        foresttrain
    }
    
    forestnumber <- if(is.null(forestnumber)){
        6
    } else if(!is.null(forestnumber)){
        forestnumber
    }
    
    cvrepeats <- if(is.null(cvrepeats)){
        1
    } else if(!is.null(cvrepeats)){
        cvrepeats
    }
    
    foresttrees <- if(is.null(foresttrees)){
        50
    } else if(!is.null(foresttrees)){
        foresttrees
    }
    
    neuralhiddenlayers <- if(is.null(neuralhiddenlayers)){
        1
    } else if(!is.null(neuralhiddenlayers)){
        neuralhiddenlayers
    }
    
    neuralhiddenunits <- if(is.null(neuralhiddenunits)){
        "1-2"
    } else if(!is.null(neuralhiddenunits)){
        neuralhiddenunits
    }
    
    neuralweightdecay <- if(is.null(neuralweightdecay)){
        "0.3-0.5"
    } else if(!is.null(neuralweightdecay)){
        neuralweightdecay
    }
    
    neuralmaxiterations <- if(is.null(neuralmaxiterations)){
        1000
    } else if(!is.null(neuralmaxiterations)){
        neuralmaxiterations
    }

    treemethod <- if(is.null(treemethod)){
        "auto"
    } else if(!is.null(treemethod)){
        treemethod
    }
    
    treedepth <- if(is.null(treedepth)){
        "5-5"
    } else if(!is.null(treedepth)){
        treedepth
    }
    
    droptree <- if(is.null(droptree)){
        "0.3-0.3"
    } else if(!is.null(droptree)){
        droptree
    } 
    
    skipdrop <- if(is.null(skipdrop)){
        "0.3-0.3"
    } else if(!is.null(skipdrop)){
        skipdrop
    }  
    
    xgbtype <- if(is.null(xgbtype)){
        "Tree"
    } else if(!is.null(xgbtype)){
        xgbtype
    }
    
    # 0 is xgboost's own default: an L1 penalty sized for one element's units can zero every leaf or coefficient for another.
    xgbalpha <- if(is.null(xgbalpha)){
        "0-0"
    } else if(!is.null(xgbalpha)){
        xgbalpha
    }
    
    xgbgamma <- if(is.null(xgbgamma)){
        "0-0"
    } else if(!is.null(xgbgamma)){
        xgbgamma
    }
    
    xgbeta <- if(is.null(xgbeta)){
        "0.1-0.1"
    } else if(!is.null(xgbeta)){
        xgbeta
    }
    
    xgblambda <- if(is.null(xgblambda)){
        "0.1-0.1"
    } else if(!is.null(xgblambda)){
        xgblambda
    }
    
    xgbsubsample <- if(is.null(xgbsubsample)){
        "0.6-0.6"
    } else if(!is.null(xgbsubsample)){
        xgbsubsample
    }
    
    xgbcolsample <- if(is.null(xgbcolsample)){
        "0.6-0.6"
    } else if(!is.null(xgbcolsample)){
        xgbcolsample
    }
    
    xgbminchild <- if(is.null(xgbminchild)){
        1
    } else if(!is.null(xgbminchild)){
        xgbminchild
    }

    xgbmaxdeltastep <- if(is.null(xgbmaxdeltastep)){
        0
    } else if(!is.null(xgbmaxdeltastep)){
        xgbmaxdeltastep
    }

    xgbscaleposweight <- if(is.null(xgbscaleposweight)){
        0
    } else if(!is.null(xgbscaleposweight)){
        xgbscaleposweight
    }
    
    bartk <- if(is.null(bartk)){
        "95-95"
    } else if(!is.null(bartk)){
        bartk
    }
    
    bartbeta <- if(is.null(bartbeta)){
        "2-2"
    } else if(!is.null(bartbeta)){
        bartbeta
    }
    
    bartnu <- if(is.null(bartnu)){
        "2-2"
    } else if(!is.null(bartnu)){
        bartnu
    }
    
    svmc <- if(is.null(svmc)){
        "2-2"
    } else if(!is.null(svmc)){
        svmc
    }
    
    svmdegree <- if(is.null(svmdegree)){
        "2-2"
    } else if(!is.null(svmdegree)){
        svmdegree
    }
    
    svmscale <- if(is.null(svmscale)){
        "2-2"
    } else if(!is.null(svmscale)){
        svmscale
    }
    
    svmsigma <- if(is.null(svmsigma)){
        "2-2"
    } else if(!is.null(svmsigma)){
        svmsigma
    }
    
    svmlength <- if(is.null(svmlength)){
        "2-2"
    } else if(!is.null(svmlength)){
        svmlength
    }

    # Chemometric tuning defaults (cal types 14-21: PLS, Cubist, glmnet, MARS) as "lo-hi" range strings, like the other tuning columns.
    plsncomp <- if(is.null(plsncomp)){
        "1-12"
    } else if(!is.null(plsncomp)){
        plsncomp
    }

    cubistcommittees <- if(is.null(cubistcommittees)){
        "1-10"
    } else if(!is.null(cubistcommittees)){
        cubistcommittees
    }

    cubistneighbors <- if(is.null(cubistneighbors)){
        "0-5"
    } else if(!is.null(cubistneighbors)){
        cubistneighbors
    }

    glmnetalpha <- if(is.null(glmnetalpha)){
        "0-1"
    } else if(!is.null(glmnetalpha)){
        glmnetalpha
    }

    glmnetlambda <- if(is.null(glmnetlambda)){
        "0.001-1"
    } else if(!is.null(glmnetlambda)){
        glmnetlambda
    }

    marsprune <- if(is.null(marsprune)){
        "2-12"
    } else if(!is.null(marsprune)){
        marsprune
    }

    marsdegree <- if(is.null(marsdegree)){
        "1-2"
    } else if(!is.null(marsdegree)){
        marsdegree
    }

    # BART's split-prior alpha (bartMachine's default 0.95); it used to share xgbAlpha.
    bartalpha <- if(is.null(bartalpha)){
        "0.95-0.95"
    } else {
        bartalpha
    }

    cal.table <- data.frame(
                CalType=cal.type,
                LineType=line.type,
                LineStructure=line.structure,
                GausBuffer=gaus.buffer,
                SplitBuffer=split.buffer,
                Deconvolution=deconvolution,
                DeconvolutionSigma=decon.sigma,
                SmoothWidth=smooth.width,
                SmoothAlpha=smooth.alpha,
                SmoothIter=smooth.iter,
                SnipIter=snip.iter,
                Compress=compress,
                Transformation=transformation,
                EnergyRange=energy.range,
                NormType=norm.type,
                Min=norm.min,
                Max=norm.max,
                ComptonType=compton.type,
                LTCross=lt.cross,
                LTWeight=lt.weight,
                DepTrans=dependent.transformation,
                ForestTry=foresttry,
                ForestMetric=forestmetric,
                ForestTC=foresttrain,
                ForestNumber=forestnumber,
                CVRepeats=cvrepeats,
                ForestTrees=foresttrees,
                NeuralHL=neuralhiddenlayers,
                NeuralHU=neuralhiddenunits,
                NeuralWD=neuralweightdecay,
                NeuralMI=neuralmaxiterations,
				TreeMethod=treemethod,
                TreeDepth=treedepth,
                DropTree=droptree,
                SkipDrop=skipdrop,
                xgbType=xgbtype,
                xgbAlpha=xgbalpha,
                xgbGamma=xgbgamma,
                xgbEta=xgbeta,
                xgbLambda=xgblambda,
                xgbSubSample=xgbsubsample,
                xgbColSample=xgbcolsample,
                xgbMinChild=xgbminchild,
                xgbMaxDeltaStep=xgbmaxdeltastep,
                xgbScalePosWeight=xgbscaleposweight,
                bartK=bartk,
                bartBeta=bartbeta,
                bartNu=bartnu,
                svmC=svmc,
                svmDegree=svmdegree,
                svmScale=svmscale,
                svmSigma=svmsigma,
                svmLength=svmlength,
                plsNComp=plsncomp,
                cubistCommittees=cubistcommittees,
                cubistNeighbors=cubistneighbors,
                glmnetAlpha=glmnetalpha,
                glmnetLambda=glmnetlambda,
                marsPrune=marsprune,
                marsDegree=marsdegree,
                Preprocess=preprocessSetting(preprocess),
                bartAlpha=bartalpha,
                stringsAsFactors=FALSE)

        return(cal.table)
}


calConditionsList <- function(cal.type=NULL, line.type=NULL, line.structure=NULL, gaus.buffer=NULL, split.buffer=NULL, deconvolution=NULL, decon.sigma=NULL, smooth.width=NULL, smooth.alpha=NULL, smooth.iter=NULL, snip.iter=NULL, compress=NULL, transformation=NULL, dependent.transformation=NULL, energy.range=NULL, norm.type=NULL, norm.min=NULL, norm.max=NULL, compton.type=NULL, foresttry=NULL, forestmetric=NULL, foresttrain=NULL, forestnumber=NULL, cvrepeats=NULL, foresttrees=NULL, neuralhiddenlayers=NULL, neuralhiddenunits=NULL, neuralweightdecay=NULL, neuralmaxiterations=NULL, treemethod=NULL, treedepth=NULL, droptree=NULL, skipdrop=NULL, xgbtype=NULL, xgbalpha=NULL, xgbgamma=NULL, xgbeta=NULL, xgblambda=NULL, xgbsubsample=NULL, xgbcolsample=NULL, xgbminchild=NULL, xgbmaxdeltastep=NULL, xgbscaleposweight=NULL, bartk=NULL, bartbeta=NULL, bartnu=NULL, svmc=NULL, svmdegree=NULL, svmscale=NULL, svmsigma=NULL, svmlength=NULL, plsncomp=NULL, cubistcommittees=NULL, cubistneighbors=NULL, glmnetalpha=NULL, glmnetlambda=NULL, marsprune=NULL, marsdegree=NULL, use.standards=TRUE, slopes=NULL, intercept=NULL, scale=NULL){
    
    cal.table <- data.frame(
                CalType=cal.type,
                LineType=line.type,
                LineStructure=line.structure,
                GausBuffer=gaus.buffer,
                SplitBuffer=split.buffer,
                Deconvolution=deconvolution,
                DeconvolutionSigma=decon.sigma,
                SmoothWidth=smooth.width,
                SmoothAlpha=smooth.alpha,
                SmoothIter=smooth.iter,
                SnipIter=snip.iter,
                Compress=compress,
                Transformation=transformation,
                EnergyRange=energy.range,
                NormType=norm.type,
                Min=norm.min,
                Max=norm.max,
                ComptonType=compton.type,
                DepTrans=dependent.transformation,
                ForestTry=foresttry,
                ForestMetric=forestmetric,
                ForestTC=foresttrain,
                ForestNumber=forestnumber,
                CVRepeats=cvrepeats,
                ForestTrees=foresttrees,
                NeuralHL=neuralhiddenlayers,
                NeuralHU=neuralhiddenunits,
                NeuralWD=neuralweightdecay,
                NeuralMI=neuralmaxiterations,
				TreeMethod=treemethod,
                TreeDepth=treedepth,
                DropTree=droptree,
                SkipDrop=skipdrop,
                xgbType=xgbtype,
                xgbAlpha=xgbalpha,
                xgbGamma=xgbgamma,
                xgbEta=xgbeta,
                xgbLambda=xgblambda,
                xgbSubSample=xgbsubsample,
                xgbColSample=xgbcolsample,
                xgbMinChild=xgbminchild,
				 xgbMaxDeltaStep=xgbmaxdeltastep,
				 xgbScalePosWeight=xgbscaleposweight,
                bartK=bartk,
                bartBeta=bartbeta,
                bartNu=bartnu,
                svmC=svmc,
                svmDegree=svmdegree,
                svmScale=svmscale,
                svmSigma=svmsigma,
                svmLength=svmlength,
                plsNComp=plsncomp,
                cubistCommittees=cubistcommittees,
                cubistNeighbors=cubistneighbors,
                glmnetAlpha=glmnetalpha,
                glmnetLambda=glmnetlambda,
                marsPrune=marsprune,
                marsDegree=marsdegree,
                stringsAsFactors=FALSE)

                cal.mode.list <- list(
                    CalTable=cal.table,
                    Slope=slopes,
                    Intercept=intercept,
                    StandardsUsed=use.standards,
                    Scale=scale)
                    
        return(cal.mode.list)
}

calConditionCompare <- function(cal.conditions.first, cal.conditions.second){
    
    cal.table.match <- identical(cal.conditions.first$CalTable, cal.conditions.second$CalTable)
    use.standards.match <- identical(cal.conditions.first$StandardsUsed, cal.conditions.second$StandardsUsed)
    all(cal.table.match, use.standards.match)
}

# Energy (keV) of a calibration line: a spectral line's principal emission from fluorescence.lines (K.alpha Ka1, K.beta Kb1, L.alpha La1, L.beta Lb1, M.line Ma1), otherwise the centre of the line's window in custom Definitions (Name, EnergyMin, EnergyMax). NA when neither gives one.
lineEnergy <- function(element.line, definitions=NULL){
    element.line <- as.character(element.line)[1]
    if(is.na(element.line)) return(NA_real_)
    if(element.line %in% spectralLines){
        parts <- strsplit(element.line, ".", fixed=TRUE)[[1]]
        emission <- c(K.alpha="Ka1", K.beta="Kb1", L.alpha="La1", L.beta="Lb1", M.line="Ma1")[paste(parts[2], parts[3], sep=".")]
        row <- fluorescence.lines[fluorescence.lines$Symbol == parts[1], , drop=FALSE]
        energy <- if(nrow(row) > 0 && isTRUE(emission %in% colnames(row))) suppressWarnings(as.numeric(row[[emission]][1])) else NA_real_
        if(isTRUE(energy > 0)) return(energy)
    }
    if(is.data.frame(definitions) && all(c("Name", "EnergyMin", "EnergyMax") %in% colnames(definitions))){
        hit <- which(as.character(definitions$Name) == element.line)
        if(length(hit) > 0){
            window <- suppressWarnings(as.numeric(c(definitions$EnergyMin[hit[1]], definitions$EnergyMax[hit[1]])))
            if(all(is.finite(window))) return(mean(window))
        }
    }
    NA_real_
}

# New curves start on ROI normalization over a window of +/- ROI_NORM_HALF_WIDTH keV around the line. In a leave-one-out comparison on three calibrations (mudrock light and trace beams, obsidian at 50 kV; 2026-11), 8 keV on the SNIP baseline was the most robust width. It was never worse than 5 keV, always better than raw total counts, and close to the best width for every set, for linear and quadratic curves alike.
ROI_NORM_HALF_WIDTH <- 8

# Energy (keV) where the spectra's data end: the top of the highest 0.1 keV bin in which at least half the channels, pooled across spectra, have counts. Some instruments report zero counts above their usable range (to 40 keV when the data stop near 15 keV), so the axis maximum can sit far above the data. NULL when no channel has counts.
spectraEnergyTop <- function(spectra, bin=0.1){
    if(!is.data.frame(spectra) || !all(c("Energy", "CPS") %in% names(spectra))) return(NULL)
    energy <- suppressWarnings(as.numeric(spectra$Energy))
    cps <- suppressWarnings(as.numeric(spectra$CPS))
    ok <- is.finite(energy) & is.finite(cps) & energy >= 0
    if(!any(ok)) return(NULL)
    index <- floor(energy[ok] / bin) + 1L
    channels <- tabulate(index)
    counted <- tabulate(index[cps[ok] > 0], nbins=length(channels))
    with_data <- which(channels > 0 & counted >= 0.5 * channels)
    if(length(with_data) == 0) return(NULL)
    max(with_data) * bin
}

# The normalization a new calibration curve starts with, as the CalTable's NormType, Min, Max and ComptonType. It is the same for every line and beam: ROI normalization on the SNIP baseline ("Baseline") over +/- ROI_NORM_HALF_WIDTH keV around the line, kept between 0 and energy.max, where the spectra's data end (spectraEnergyTop). An unknown energy.max leaves the window uncut. A line with no window to centre (unknown energy, or at or beyond energy.max) starts on total counts of the SNIP baseline instead, with the old 11-11.2 keV window kept for Min and Max.
defaultNormalization <- function(element, definitions=NULL, energy.max=NULL){
    energy <- lineEnergy(element, definitions)
    top <- suppressWarnings(as.numeric(energy.max)[1])
    if(!isTRUE(top > 0)) top <- Inf
    if(isTRUE(energy < top)){
        list(NormType=3, Min=round(max(0, energy - ROI_NORM_HALF_WIDTH), 3), Max=round(min(energy + ROI_NORM_HALF_WIDTH, top), 3), ComptonType="Baseline")
    } else {
        list(NormType=2, Min=11, Max=11.2, ComptonType="Baseline")
    }
}

# The normalization defaults before defaultNormalization (time, 11-11.2 keV, raw). importCalConditions reads a CalTable that lacks these columns as this, so a change to the defaults never changes how a saved model is read.
LEGACY_NORMALIZATION <- list(NormType=1, Min=11, Max=11.2, ComptonType="Raw")

# Settings for the placeholder model defaultCalList gives an element that has values but no saved model. Its CalTable seeds the Cal Curves controls, so it takes the same defaults as a new element; the placeholder lm is fitted on raw intensities whatever the CalTable says, and Delete keeps calListCompress from saving it.
deleteCalConditions <- function(element, number.of.standards, definitions=NULL, energy.max=NULL){
    cal.condition <- as.numeric(3)
    line.type=as.character("Narrow")
    line.structure <- if(element %in% spectralLines){
        as.character("gaussian")
    } else if(!element %in% spectralLines){
        as.character("gaussian")
    }
    gaus.buffer <- 0.02
    split.buffer <- 0.1
    deconvolution <- "None"
    decon.sigma <- 0.07
    smooth.width <- 5
    smooth.alpha <- 2.5
    smooth.iter <- 20
    snip.iter <- 20
    compress <- as.character("100 eV")
    transformation <- as.character("None")
    energy.range <- as.character("0.7-37")
    norm.defaults <- defaultNormalization(element, definitions, energy.max)
    norm.condition <- norm.defaults$NormType
    norm.min <- norm.defaults$Min
    norm.max <- norm.defaults$Max
    compton.type <- norm.defaults$ComptonType
    dependent.transformation <- as.character("None")
    
    foresttry <- as.numeric(7)
    forestmetric <- as.character("MAE")
    foresttrain <- as.character("boot")
    forestnumber <- as.numeric(10)
    cvrepeats <- as.numeric(1)
    foresttrees <- as.numeric(100)
    neuralhiddenlayers <- as.numeric(1)
    neuralhiddenunits <- paste0(1, "-", 4)
    neuralweightdecay <- paste0(0.1, "-", 0.5)
    neuralmaxiterations <- as.numeric(1000)
	treemethod <- as.character("auto")
    xgbtype <- as.character("Tree")
    treedepth <- as.character("5-5")
    droptree <- as.character("0.3-0.3")
    skipdrop <- as.character("0.3-0.3")
    xgbalpha <- as.character("0-0")
    xgbgamma <- as.character("0-0")
    xgbeta <- as.character("0.1-0.1")
    xgblambda <- as.character("0.1-0.1")
    xgbsubsample <- as.character("0.6-0.6")
    xgbcolsample <- as.character("0.6-0.6")
    xgbminchild <- as.numeric(1)
	xgbmaxdeltastep <- as.numeric(0)
	xgbscaleposweight <- as.numeric(0)
    bartk <- as.character("95-95")
    bartbeta <- as.character("2-2")
    bartnu <- as.character("2-2")
    svmc <- as.character("2-2")
    svmdegree <- as.character("2-2")
    svmscale <- as.character("2-2")
    svmsigma <- as.character("2-2")
    svmlength <- as.character("2-2")
    plsncomp <- as.character("1-12")
    cubistcommittees <- as.character("1-10")
    cubistneighbors <- as.character("0-5")
    glmnetalpha <- as.character("0-1")
    glmnetlambda <- as.character("0.001-1")
    marsprune <- as.character("2-12")
    marsdegree <- as.character("1-2")
    lt.cross <- as.character("Additive")
    lt.weight <- as.character("1961")

    cal.table <- data.frame(
    CalType=cal.condition,
    LineType=line.type,
    LineStructure=line.structure,
    GausBuffer=gaus.buffer,
    SplitBuffer=split.buffer,
    Deconvolution=deconvolution,
    Compress=compress,
    Transformation=transformation,
    EnergyRange=energy.range,
    NormType=norm.condition,
    Min=norm.min,
    Max=norm.max,
    ComptonType=compton.type,
    LTCross=lt.cross,
    LTWeight=lt.weight,
    DepTrans=dependent.transformation,
    ForestTry=foresttry,
    ForestMetric=forestmetric,
    ForestTC=foresttrain,
    ForestNumber=forestnumber,
    CVRepeats=cvrepeats,
    ForestTrees=foresttrees,
    NeuralHL=neuralhiddenlayers,
    NeuralHU=neuralhiddenunits,
    NeuralWD=neuralweightdecay,
    NeuralMI=neuralmaxiterations,
	TreeMethod=treemethod,
    TreeDepth=treedepth,
    DropTree=droptree,
    SkipDrop=skipdrop,
    xgbType=xgbtype,
    xgbAlpha=xgbalpha,
    xgbGamma=xgbgamma,
    xgbEta=xgbeta,
    xgbLambda=xgblambda,
    xgbSubSample=xgbsubsample,
    xgbColSample=xgbcolsample,
    xgbMinChild=xgbminchild,
	xgbMaxDeltaStep=xgbmaxdeltastep,
	xgbScalePosWeight=xgbscaleposweight,
    bartK=bartk,
    bartBeta=bartbeta,
    bartNu=bartnu,
    svmC=svmc,
    svmDegree=svmdegree,
    svmScale=svmscale,
    svmSigma=svmsigma,
    svmLength=svmlength,
    plsNComp=plsncomp,
    cubistCommittees=cubistcommittees,
    cubistNeighbors=cubistneighbors,
    glmnetAlpha=glmnetalpha,
    glmnetLambda=glmnetlambda,
    marsPrune=marsprune,
    marsDegree=marsdegree,
    Preprocess="None",
    bartAlpha="0.95-0.95",
    Delete=TRUE,
    stringsAsFactors=FALSE)
    
    slope.corrections <- element
    
    intercept.corrections <- NULL
    
    standards.used <- rep(TRUE, number.of.standards)
    
    scale <- list(Min=0, Max=1)
    
    #standards.used <- vals$keeprows
    
    cal.mode.list <- list(CalTable=cal.table, Slope=slope.corrections, Intercept=intercept.corrections, StandardsUsed=standards.used, Scale=scale)
    return(cal.mode.list)
}

# Settings for an element without a saved model. definitions (custom lines' Name, EnergyMin, EnergyMax) gives custom lines an energy for defaultNormalization, and energy.max (spectraEnergyTop) is where the spectra's data end.
defaultCalConditions <- function(element, number.of.standards, definitions=NULL, energy.max=NULL){
    cal.condition <- as.numeric(3)
    line.type=as.character("Narrow")
    line.structure <- if(element %in% spectralLines){
        as.character("gaussian")
    } else if(!element %in% spectralLines){
        as.character("gaussian")
    }
    gaus.buffer=0.02
    split.buffer=0.1
    deconvolution="None"
    decon.sigma <- 0.07
    smooth.width <- 5
    smooth.alpha <- 2.5
    smooth.iter <- 20
    snip.iter <- 20
    compress <- as.character("100 eV")
    transformation <- as.character("None")
    energy.range <- as.character("0.7-37")
    norm.defaults <- defaultNormalization(element, definitions, energy.max)
    norm.condition <- norm.defaults$NormType
    norm.min <- norm.defaults$Min
    norm.max <- norm.defaults$Max
    compton.type <- norm.defaults$ComptonType
    dependent.transformation <- as.character("None")

    foresttry <- as.numeric(7)
    forestmetric <- as.character("MAE")
    foresttrain <- as.character("boot")
    forestnumber <- as.numeric(10)
    cvrepeats <- as.numeric(1)
    foresttrees <- as.numeric(100)
    neuralhiddenlayers <- as.numeric(1)
    neuralhiddenunits <- paste0(1, "-", 4)
    neuralweightdecay <- paste0(0.1, "-", 0.5)
    neuralmaxiterations <- as.numeric(1000)
    xgbtype <- as.character("Tree")
	treemethod <- "auto"
    treedepth <- as.character("5-5")
    droptree=as.character("0.3-0.3")
    skipdrop=as.character("0.3-0.3")
    xgbalpha <- as.character("0-0")
    xgbgamma <- as.character("0-0")
    xgbeta <- as.character("0.1-0.1")
    xgblambda <- as.character("0.1-0.1")
    xgbsubsample <- as.character("0.6-0.6")
    xgbcolsample <- as.character("0.6-0.6")
    xgbminchild <- as.numeric(1)
	xgbmaxdeltastep <- as.numeric(0)
	xgbscaleposweight <- as.numeric(0)
    bartk <- as.character("95-95")
    bartbeta <- as.character("2-2")
    bartnu <- as.character("2-2")
    svmc <- as.character("2-2")
    svmdegree <- as.character("2-2")
    svmscale <- as.character("2-2")
    svmsigma <- as.character("2-2")
    svmlength <- as.character("2-2")
    plsncomp <- as.character("1-12")
    cubistcommittees <- as.character("1-10")
    cubistneighbors <- as.character("0-5")
    glmnetalpha <- as.character("0-1")
    glmnetlambda <- as.character("0.001-1")
    marsprune <- as.character("2-12")
    marsdegree <- as.character("1-2")
    lt.cross <- as.character("Additive")
    lt.weight <- as.character("1961")

    cal.table <- data.frame(
        CalType=cal.condition,
        LineType=line.type,
        LineStructure=line.structure,
        GausBuffer=gaus.buffer,
        SplitBuffer=split.buffer,
        Deconvolution=deconvolution,
        DeconvolutionSigma=decon.sigma,
        SmoothWidth=smooth.width,
        SmoothAlpha=smooth.alpha,
        SmoothIter=smooth.iter,
        SnipIter=snip.iter,
        Compress=compress,
        Transformation=transformation,
        EnergyRange=energy.range,
        NormType=norm.condition,
        Min=norm.min,
        Max=norm.max,
        ComptonType=compton.type,
        LTCross=lt.cross,
        LTWeight=lt.weight,
        DepTrans=dependent.transformation,
        ForestTry=foresttry,
        ForestMetric=forestmetric,
        ForestTC=foresttrain,
        ForestNumber=forestnumber,
        CVRepeats=cvrepeats,
        ForestTrees=foresttrees,
        NeuralHL=neuralhiddenlayers,
        NeuralHU=neuralhiddenunits,
        NeuralWD=neuralweightdecay,
        NeuralMI=neuralmaxiterations,
		TreeMethod=treemethod,
        TreeDepth=treedepth,
        DropTree=droptree,
        SkipDrop=skipdrop,
        xgbType=xgbtype,
        xgbAlpha=xgbalpha,
        xgbGamma=xgbgamma,
        xgbEta=xgbeta,
        xgbLambda=xgblambda,
        xgbSubSample=xgbsubsample,
        xgbColSample=xgbcolsample,
        xgbMinChild=xgbminchild,
		xgbMaxDeltaStep=xgbmaxdeltastep,
		xgbScalePosWeight=xgbscaleposweight,
        bartK=bartk,
        bartBeta=bartbeta,
        bartNu=bartnu,
        svmC=svmc,
        svmDegree=svmdegree,
        svmScale=svmscale,
        svmSigma=svmsigma,
        svmLength=svmlength,
        plsNComp=plsncomp,
        cubistCommittees=cubistcommittees,
        cubistNeighbors=cubistneighbors,
        glmnetAlpha=glmnetalpha,
        glmnetLambda=glmnetlambda,
        marsPrune=marsprune,
        marsDegree=marsdegree,
        Preprocess="None",
        bartAlpha="0.95-0.95",
        stringsAsFactors=FALSE)
    
    slope.corrections <- element
    
    intercept.corrections <- NULL
    
    standards.used <- rep(TRUE, number.of.standards)
    
    scale <- list(Min=0, Max=1)
    
    #standards.used <- vals$keeprows
    
    cal.mode.list <- list(CalTable=cal.table, Slope=slope.corrections, Intercept=intercept.corrections, StandardsUsed=standards.used, Scale=scale)
    return(cal.mode.list)
}

importCalConditionsDetail <- function(element, calList, number.of.standards=NULL){
    
    number.of.standards <- if(is.null(number.of.standards)){
        length(calList[[element]][[1]]$StandardsUsed)
    } else if(!is.null(number.of.standards)){
        number.of.standards
    }
    
    default.cal.conditions <- defaultCalConditions(element=element, number.of.standards=number.of.standards)
    
    imported.cal.conditions <- calList[[element]][[1]]
    
    cal.condition <- if("CalType" %in% colnames(imported.cal.conditions$CalTable)){
         as.numeric(as.character(imported.cal.conditions$CalTable$CalType[1]))
    } else if(!"CalType" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$CalType
    }
    
    line.condition <- if("LineType" %in% colnames(imported.cal.conditions$CalTable)){
         as.character(imported.cal.conditions$CalTable$LineType[1])
    } else if(!"LineType" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$LineType
    }
    
    line.structure.condition <- if("LineStructure" %in% colnames(imported.cal.conditions$CalTable)){
         as.character(imported.cal.conditions$CalTable$LineStructure[1])
    } else if(!"LineStructure" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$LineStructure
    }
    
    gaus.buffer <- if("GausBuffer" %in% colnames(imported.cal.conditions$CalTable)){
         as.numeric(imported.cal.conditions$CalTable$GausBuffer[1])
    } else if(!"GausBuffer" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$GausBuffer
    }
    
    split.buffer <- if("SplitBuffer" %in% colnames(imported.cal.conditions$CalTable)){
         as.numeric(imported.cal.conditions$CalTable$SplitBuffer[1])
    } else if(!"SplitBuffer" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$SplitBuffer
    }
    
    deconvolution <- if("Deconvolution" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Deconvolution[1])
    } else if(!"Deconvolution" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Deconvolution
    }
    
    decon.sigma <- if("DeconvolutionSigma" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$DeconvolutionSigma[1])
    } else if(!"DeconvolutionSigma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DeconvolutionSigma
    }
    
    smooth.width <- if("SmoothWidth" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothWidth[1])
    } else if(!"SmoothWidth" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothWidth
    }
    
    smooth.alpha <- if("SmoothAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothAlpha[1])
    } else if(!"SmoothAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothAlpha
    }
    
    smooth.iter <- if("SmoothIter" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothIter[1])
    } else if(!"SmoothIter" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothIter
    }
    
    snip.iter <- if("SnipIter" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SnipIter[1])
    } else if(!"SnipIter" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SnipIter
    }
    
    compress.condition <- if("Compress" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Compress[1])
    } else if(!"Compress" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Compress
    }
    
    transformation.condition <- if("Transformation" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Transformation[1])
    } else if(!"Transformation" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Transformation
    }
    
    energyrange.condition <- if("EnergyRange" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$EnergyRange[1])
    } else if(!"EnergyRange" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$EnergyRange
    }
    
    
    # Normalization columns a saved CalTable lacks read as LEGACY_NORMALIZATION, not as the current defaults, so the model is read with the normalization it was trained on.
    norm.condition <- if("NormType" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NormType[1]))
    } else if(!"NormType" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$NormType
    }
    
    norm.min <- if("Min" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$Min[1]))
    } else if(!"Min" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$Min
    }
    
    norm.max <- if("Max" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$Max[1]))
    } else if(!"Max" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$Max
    }
    
    compton.type <- if("ComptonType" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ComptonType[1])
    } else if(!"ComptonType" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$ComptonType
    }
    
    dependent.transformation <- if("DepTrans" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$DepTrans[1])
    } else if(!"DepTrans" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DepTrans
    }
    
    # Classic Lucas-Tooth fields: older .quants have neither column, so missing or unknown values fall back to the additive behavior.
    lt.cross <- if("LTCross" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LTCross[1])
    } else if(!"LTCross" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LTCross
    }
    if(is.null(lt.cross) || length(lt.cross)==0 || is.na(lt.cross) || !lt.cross %in% c("Additive", "Classic")){
        lt.cross <- "Additive"
    }

    lt.weight <- if("LTWeight" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LTWeight[1])
    } else if(!"LTWeight" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LTWeight
    }
    if(is.null(lt.weight) || length(lt.weight)==0 || is.na(lt.weight) || !lt.weight %in% c("None", "1961")){
        lt.weight <- "1961"
    }

    foresttry <- if("ForestTry" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestTry[1]))
    } else if(!"ForestTry" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTry
    }
    
    forestmetric <- if("ForestMetric" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ForestMetric[1])
    } else if(!"ForestMetric" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestMetric
    }
    
    foresttrain <- if("ForestTC" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ForestTC[1])
    } else if(!"ForestTC" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTC
    }
    
    forestnumber <- if("ForestNumber" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestNumber[1]))
    } else if(!"ForestNumber" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestNumber
    }
    
    cvrepeats <- if("CVRepeats" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$CVRepeats[1]))
    } else if(!"CVRepeats" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$CVRepeats
    }
    
    foresttrees <- if("ForestTrees" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestTrees[1]))
    } else if(!"ForestTrees" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTrees
    }
    
    neuralhiddenlayers <- if("NeuralHL" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NeuralHL[1]))
    } else if(!"NeuralHL" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralHL
    }
    
    neuralhiddenunits <- if("NeuralHU" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==6 | cal.condition==7){
             paste0(calList[[element]][[2]]$bestTune$size, "-", calList[[element]][[2]]$bestTune$size)
        } else if(!cal.condition==6 | !cal.condition==7){
            as.character(imported.cal.conditions$CalTable$NeuralHU[1])
        }
    } else if(!"NeuralHU" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralHU
    }
    
    neuralweightdecay <- if("NeuralWD" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==6 | cal.condition==7){
            if(neuralhiddenlayers==1){
                paste0(calList[[element]][[2]]$bestTune$decay, "-", calList[[element]][[2]]$bestTune$decay)
            } else if(neuralhiddenlayers > 1){
                as.character(imported.cal.conditions$CalTable$NeuralWD[1])
            }
        } else if(!cal.condition==6 | !cal.condition==7){
            imported.cal.conditions$CalTable$NeuralWD
        }
    } else if(!"NeuralWD" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralWD
    }
    
    neuralmaxiterations <- if("NeuralMI" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NeuralMI[1]))
    } else if(!"NeuralMI" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralMI
    }
    
    xgbtype <- if("xgbType" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$xgbType[1])
    } else if(!"xgbType" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbType
    }

    treemethod <- if("TreeMethod" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$TreeMethod[1])
    } else if(!"TreeMethod" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$TreeMethod
    }
    
    treedepth <- if("TreeDepth" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Tree"){
            paste0(calList[[element]][[2]]$bestTune$max_depth, "-", calList[[element]][[2]]$bestTune$max_depth)
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype!="Tree"){
            default.cal.conditions$CalTable$TreeDepth
        }
    } else if(!"TreeDepth" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$TreeDepth
    }
    
    droptree <- if("DropTree" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Dart"){
            paste0(calList[[element]][[2]]$bestTune$drop_tree, "-", calList[[element]][[2]]$bestTune$drop_tree)
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype!="Dart"){
            default.cal.conditions$CalTable$DropTree
        }
    } else if(!"DropTree" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DropTree
    } 
    
    skipdrop <- if("SkipDrop" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Dart"){
            paste0(calList[[element]][[2]]$bestTune$skip_drop, "-", calList[[element]][[2]]$bestTune$skip_drop)
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype!="Dart"){
            default.cal.conditions$CalTable$SkipDrop
        }
    } else if(!"SkipDrop" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SkipDrop
    }  
    
    xgbalpha <- if("xgbAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Linear"){
            paste0(calList[[element]][[2]]$bestTune$alpha, "-", calList[[element]][[2]]$bestTune$alpha)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbAlpha[1])
        }
    } else if(!"xgbAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbAlpha
    }
    
    xgbgamma <- if("xgbGamma" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            paste0(calList[[element]][[2]]$bestTune$gamma, "-", calList[[element]][[2]]$bestTune$gamma)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbGamma[1])
        }
    } else if(!"xgbGamma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbGamma
    }
    
    xgbeta <- if("xgbEta" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9){
            paste0(calList[[element]][[2]]$bestTune$eta, "-", calList[[element]][[2]]$bestTune$eta)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbEta[1])
        }
    } else if(!"xgbEta" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbEta
    }
    
    xgblambda <- if("xgbLambda" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Linear"){
            paste0(calList[[element]][[2]]$bestTune$lambda, "-", calList[[element]][[2]]$bestTune$lambda)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbLambda[1])
        }
    } else if(!"xgbLambda" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbLambda
    }
    
    xgbsubsample <- if("xgbSubSample" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            paste0(calList[[element]][[2]]$bestTune$subsample, "-", calList[[element]][[2]]$bestTune$subsample)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbSubSample[1])
        }
    } else if(!"xgbSubSample" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbSubSample
    }
    
    xgbcolsample <- if("xgbColSample" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            paste0(calList[[element]][[2]]$bestTune$colsample_bytree, "-", calList[[element]][[2]]$bestTune$colsample_bytree)
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbColSample[1])
        }
    } else if(!"xgbColSample" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbColSample
    }

    xgbminchild <- if("xgbMinChild" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
           calList[[element]][[2]]$bestTune$min_child_weight
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMinChild[1]))
        }
    } else if(!"xgbMinChild" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbMinChild
    }

    xgbmaxdeltastep <- if("xgbMaxDeltaStep" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
           calList[[element]][[2]]$bestTune$max_delta_step
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMaxDeltaStep[1]))
        }
    } else if(!"xgbMaxDeltaStep" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbMaxDeltaStep
    }

    xgbscaleposweight <- if("xgbScalePosWeight" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
           calList[[element]][[2]]$bestTune$scale_pos_weight
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbScalePosWeight[1]))
        }
    } else if(!"xgbScalePosWeight" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbScalePosWeight
    }
    
    bartk <- if("bartK" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            # The k slider is a percentage that training maps through dnorminv(), so the stored setting is restored rather than the tuned k.
            as.character(imported.cal.conditions$CalTable$bartK[1])
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartK[1])
        }
    } else if(!"bartK" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartK
    }
    
    bartbeta <- if("bartBeta" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            paste0(calList[[element]][[2]]$bestTune$beta, "-", calList[[element]][[2]]$bestTune$beta)
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartBeta[1])
        }
    } else if(!"bartBeta" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartBeta
    }
    
    bartnu <- if("bartNu" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            paste0(calList[[element]][[2]]$bestTune$nu, "-", calList[[element]][[2]]$bestTune$nu)
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartNu[1])
        }
    } else if(!"bartNu" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartNu
    }
    
    svmc <- if("svmC" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if("C" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$C, "-", calList[[element]][[2]]$bestTune$C)
            } else {
                as.character(imported.cal.conditions$CalTable$svmC[1])
            }
        } else if(cal.condition==12 | cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmC[1])
        }
    } else if(!"svmC" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmC
    }
    
    svmdegree <- if("svmDegree" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13 && xgbtype=="Polynomial"){
            if("degree" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$degree, "-", calList[[element]][[2]]$bestTune$degree)
            } else {
                as.character(imported.cal.conditions$CalTable$svmDegree[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmDegree[1])
        }
    } else if(!"svmDegree" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmDegree
    }
    
    svmscale <- if("svmScale" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13 && xgbtype=="Polynomial"){
            if("scale" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$scale, "-", calList[[element]][[2]]$bestTune$scale)
            } else {
                as.character(imported.cal.conditions$CalTable$svmScale[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmScale[1])
        }
    } else if(!"svmScale" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmScale
    }
    
    svmsigma <- if("svmSigma" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if(xgbtype=="Radial" | xgbtype=="Radial Cost" | xgbtype=="Radial Sigma"){
                if("sigma" %in% names(calList[[element]][[2]]$bestTune)){
                    paste0(calList[[element]][[2]]$bestTune$sigma, "-", calList[[element]][[2]]$bestTune$sigma)
                } else {
                    as.character(imported.cal.conditions$CalTable$svmSigma[1])
                }
            } else {
                as.character(imported.cal.conditions$CalTable$svmSigma[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmSigma[1])
        }
    } else if(!"svmSigma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmSigma
    }
    
    svmlength <- if("svmLength" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if(xgbtype=="Boundrange String"){
                if("length" %in% names(calList[[element]][[2]]$bestTune)){
                    paste0(calList[[element]][[2]]$bestTune$length, "-", calList[[element]][[2]]$bestTune$length)
                } else {
                    as.character(imported.cal.conditions$CalTable$svmLength[1])
                }
            } else {
                as.character(imported.cal.conditions$CalTable$svmLength[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmLength[1])
        }
    } else if(!"svmLength" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmLength
    }
    
    slope.corrections <- if("Slope" %in% names(imported.cal.conditions)){
        if(is.null(imported.cal.conditions$Slope)){
            default.cal.conditions$Slope
        } else if(!is.null(imported.cal.conditions$Slope)){
            as.character(imported.cal.conditions$Slope)
        }
    } else if(!"Slope" %in% names(imported.cal.conditions)){
        default.cal.conditions$Slope
    }
    
    intercept.corrections <- if("Intercept" %in% names(imported.cal.conditions)){
        # An empty selection keeps its stored form: older calibrations saved character(0), which the Lucas-Tooth preps treat as an intercept correction and their models were fit with, while current ones save NULL.
        if(is.null(imported.cal.conditions$Intercept)) NULL else as.character(imported.cal.conditions$Intercept)
    } else if(!"Intercept" %in% names(imported.cal.conditions)){
        default.cal.conditions$Intercept
    }
    # With Time or Total Counts normalization the character(0) form makes the Lucas-Tooth Intensity column constant, so a stored lm that kept an Intensity coefficient was fit without it and reads as NULL.
    if(!is.null(intercept.corrections) && length(intercept.corrections) == 0 && isTRUE(as.numeric(imported.cal.conditions$CalTable$CalType[1]) == 3) &&
       isTRUE(as.numeric(imported.cal.conditions$CalTable$NormType[1]) %in% c(1, 2))){
        stored.model <- tryCatch(calList[[element]][[2]], error=function(e) NULL)
        if(inherits(stored.model, "lm") && "Intensity" %in% names(coef(stored.model)) && !is.na(coef(stored.model)[["Intensity"]])) intercept.corrections <- NULL
    }
    
    standards.used <- if("StandardsUsed" %in% names(imported.cal.conditions)){
        imported.cal.conditions$StandardsUsed
    } else if(!"StandardsUsed" %in% names(imported.cal.conditions)){
        default.cal.conditions$StandardsUsed
    }
    

    # Chemometric tuning columns (cal types 14-21): the trained model's bestTune, else the stored column, else the defaults (older .quants have none of these columns).
    chem_defaults <- c(plsNComp="1-12", cubistCommittees="1-10", cubistNeighbors="0-5",
                       glmnetAlpha="0-1", glmnetLambda="0.001-1", marsPrune="2-12", marsDegree="1-2")
    chem_import <- function(col, tune_name, chem_types){
        stored <- if(col %in% colnames(imported.cal.conditions$CalTable)){
            as.character(imported.cal.conditions$CalTable[[col]][1])
        } else {
            NULL
        }
        if(is.null(stored) || length(stored) == 0 || is.na(stored)) stored <- chem_defaults[[col]]
        bt <- tryCatch(calList[[element]][[2]]$bestTune, error=function(e) NULL)
        if(cal.condition %in% chem_types && !is.null(bt) && tune_name %in% names(bt)){
            v <- as.numeric(bt[[tune_name]])
            if(is.finite(v)) paste0(v, "-", v) else stored
        } else {
            stored
        }
    }
    plsncomp <- chem_import("plsNComp", "ncomp", c(14, 15))
    cubistcommittees <- chem_import("cubistCommittees", "committees", c(16, 17))
    cubistneighbors <- chem_import("cubistNeighbors", "neighbors", c(16, 17))
    glmnetalpha <- chem_import("glmnetAlpha", "alpha", c(18, 19))
    glmnetlambda <- chem_import("glmnetLambda", "lambda", c(18, 19))
    marsprune <- chem_import("marsPrune", "nprune", c(20, 21))
    marsdegree <- chem_import("marsDegree", "degree", c(20, 21))

    cal.table <- data.frame(
        CalType=cal.condition,
        LineType=line.condition,
        LineStructure=line.structure.condition,
        GausBuffer=gaus.buffer,
        SplitBuffer=split.buffer,
        Deconvolution=deconvolution,
        DeconvolutionSigma=decon.sigma,
        SmoothWidth=smooth.width,
        SmoothAlpha=smooth.alpha,
        SmoothIter=smooth.iter,
        SnipIter=snip.iter,
        Compress=compress.condition,
        Transformation=transformation.condition,
        EnergyRange=energyrange.condition,
        NormType=norm.condition,
        Min=norm.min,
        Max=norm.max,
        ComptonType=compton.type,
        LTCross=lt.cross,
        LTWeight=lt.weight,
        DepTrans=dependent.transformation,
        ForestTry=foresttry,
        ForestMetric=forestmetric,
        ForestTC=foresttrain,
        ForestNumber=forestnumber,
        CVRepeats=cvrepeats,
        ForestTrees=foresttrees,
        NeuralHL=neuralhiddenlayers,
        NeuralHU=neuralhiddenunits,
        NeuralWD=neuralweightdecay,
        NeuralMI=neuralmaxiterations,
		TreeMethod=treemethod,
        TreeDepth=treedepth,
        DropTree=droptree,
        SkipDrop=skipdrop,
        xgbType=xgbtype,
        xgbAlpha=xgbalpha,
        xgbGamma=xgbgamma,
        xgbEta=xgbeta,
        xgbLambda=xgblambda,
        xgbSubSample=xgbsubsample,
        xgbColSample=xgbcolsample,
        xgbMinChild=xgbminchild,
		xgbMaxDeltaStep=xgbmaxdeltastep,
		xgbScalePosWeight=xgbscaleposweight,
        bartK=bartk,
        bartBeta=bartbeta,
        bartNu=bartnu,
        svmC=svmc,
        svmDegree=svmdegree,
        svmScale=svmscale,
        svmSigma=svmsigma,
        svmLength=svmlength,
        plsNComp=plsncomp,
        cubistCommittees=cubistcommittees,
        cubistNeighbors=cubistneighbors,
        glmnetAlpha=glmnetalpha,
        glmnetLambda=glmnetlambda,
        marsPrune=marsprune,
        marsDegree=marsdegree,
        stringsAsFactors=FALSE)
        
        cal.mode.list <- list(CalTable=cal.table, Slope=slope.corrections, Intercept=intercept.corrections, StandardsUsed=standards.used)
        return(cal.mode.list)
}

importCalConditions <- function(element, calList, number.of.standards=NULL, temp=FALSE){
    
    number.of.standards <- if(is.null(number.of.standards)){
        length(calList[[element]][[1]]$StandardsUsed)
    } else if(!is.null(number.of.standards)){
        number.of.standards
    }
    
    default.cal.conditions <- defaultCalConditions(element=element, number.of.standards=number.of.standards)
    
    imported.cal.conditions <- calList[[element]][[1]]
    
    cal.condition <- if("CalType" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$CalType[1]))
    } else if(!"CalType" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$CalType
    }
    
    line.condition <- if("LineType" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LineType[1])
    } else if(!"LineType" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LineType
    }
    
    line.structure.condition <- if("LineStructure" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LineStructure[1])
    } else if(!"LineStructure" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LineStructure
    }
    
    gaus.buffer <- if("GausBuffer" %in% colnames(imported.cal.conditions$CalTable)){
         as.numeric(imported.cal.conditions$CalTable$GausBuffer[1])
    } else if(!"GausBuffer" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$GausBuffer
    }
    
    split.buffer <- if("SplitBuffer" %in% colnames(imported.cal.conditions$CalTable)){
         as.numeric(imported.cal.conditions$CalTable$SplitBuffer[1])
    } else if(!"SplitBuffer" %in% colnames(imported.cal.conditions$CalTable)){
       default.cal.conditions$CalTable$SplitBuffer
    }
    
    deconvolution <- if("Deconvolution" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Deconvolution[1])
    } else if(!"Deconvolution" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Deconvolution
    }
    
    decon.sigma <- if("DeconvolutionSigma" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$DeconvolutionSigma[1])
    } else if(!"DeconvolutionSigma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DeconvolutionSigma
    }
    
    smooth.width <- if("SmoothWidth" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothWidth[1])
    } else if(!"SmoothWidth" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothWidth
    }
    
    smooth.alpha <- if("SmoothAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothAlpha[1])
    } else if(!"SmoothAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothAlpha
    }
    
    smooth.iter <- if("SmoothIter" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SmoothIter[1])
    } else if(!"SmoothIter" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SmoothIter
    }
    
    snip.iter <- if("SnipIter" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$SnipIter[1])
    } else if(!"SnipIter" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SnipIter
    }
    
    compress.condition <- if("Compress" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Compress[1])
    } else if(!"Compress" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Compress
    }
    
    transformation.condition <- if("Transformation" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$Transformation[1])
    } else if(!"Transformation" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$Transformation
    }
    
    energyrange.condition <- if("EnergyRange" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$EnergyRange[1])
    } else if(!"EnergyRange" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$EnergyRange
    }
    
    
    # Normalization columns a saved CalTable lacks read as LEGACY_NORMALIZATION, not as the current defaults, so the model is read with the normalization it was trained on.
    norm.condition <- if("NormType" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NormType[1]))
    } else if(!"NormType" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$NormType
    }
    
    norm.min <- if("Min" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$Min[1]))
    } else if(!"Min" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$Min
    }
    
    norm.max <- if("Max" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$Max[1]))
    } else if(!"Max" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$Max
    }
    
    compton.type <- if("ComptonType" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ComptonType[1])
    } else if(!"ComptonType" %in% colnames(imported.cal.conditions$CalTable)){
        LEGACY_NORMALIZATION$ComptonType
    }
    
    dependent.transformation <- if("DepTrans" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$DepTrans[1])
    } else if(!"DepTrans" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DepTrans
    }
    
    # Classic Lucas-Tooth fields: older .quants have neither column, so missing or unknown values fall back to the additive behavior.
    lt.cross <- if("LTCross" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LTCross[1])
    } else if(!"LTCross" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LTCross
    }
    if(is.null(lt.cross) || length(lt.cross)==0 || is.na(lt.cross) || !lt.cross %in% c("Additive", "Classic")){
        lt.cross <- "Additive"
    }

    lt.weight <- if("LTWeight" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$LTWeight[1])
    } else if(!"LTWeight" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$LTWeight
    }
    if(is.null(lt.weight) || length(lt.weight)==0 || is.na(lt.weight) || !lt.weight %in% c("None", "1961")){
        lt.weight <- "1961"
    }

    foresttry <- if("ForestTry" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestTry[1]))
    } else if(!"ForestTry" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTry
    }
    
    forestmetric <- if("ForestMetric" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ForestMetric[1])
    } else if(!"ForestMetric" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestMetric
    }
    
    foresttrain <- if("ForestTC" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$ForestTC[1])
    } else if(!"ForestTC" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTC
    }
    
    forestnumber <- if("ForestNumber" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestNumber[1]))
    } else if(!"ForestNumber" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestNumber
    }
    
    cvrepeats <- if("CVRepeats" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$CVRepeats[1]))
    } else if(!"CVRepeats" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$CVRepeats
    }
    
    foresttrees <- if("ForestTrees" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$ForestTrees[1]))
    } else if(!"ForestTrees" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$ForestTrees
    }
    
    neuralhiddenlayers <- if("NeuralHL" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NeuralHL[1]))
    } else if(!"NeuralHL" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralHL
    }
    
    neuralhiddenunits <- if("NeuralHU" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==6 | cal.condition==7){
            as.character(imported.cal.conditions$CalTable$NeuralHU[1])
        } else if(!cal.condition==6 | !cal.condition==7){
            as.character(imported.cal.conditions$CalTable$NeuralHU[1])
        }
    } else if(!"NeuralHU" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralHU
    }
    
    neuralweightdecay <- if("NeuralWD" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==6 | cal.condition==7){
            if(neuralhiddenlayers==1){
                as.character(imported.cal.conditions$CalTable$NeuralWD[1])
            } else if(neuralhiddenlayers > 1){
                as.character(imported.cal.conditions$CalTable$NeuralWD[1])
            }
        } else if(!cal.condition==6 | !cal.condition==7){
            imported.cal.conditions$CalTable$NeuralWD
        }
    } else if(!"NeuralWD" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralWD
    }
    
    neuralmaxiterations <- if("NeuralMI" %in% colnames(imported.cal.conditions$CalTable)){
        as.numeric(as.character(imported.cal.conditions$CalTable$NeuralMI[1]))
    } else if(!"NeuralMI" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$NeuralMI
    }
    
    xgbtype <- if("xgbType" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$xgbType[1])
    } else if(!"xgbType" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbType
    }

    treemethod <- if("TreeMethod" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$TreeMethod[1])
    } else if(!"TreeMethod" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$TreeMethod
    }
    
    treedepth <- if("TreeDepth" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.character(imported.cal.conditions$CalTable$TreeDepth[1])
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype=="Linear"){
            default.cal.conditions$CalTable$TreeDepth
        }
    } else if(!"TreeDepth" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$TreeDepth
    }
    
    droptree <- if("DropTree" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Dart"){
            as.character(imported.cal.conditions$CalTable$DropTree[1])
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype!="Dart"){
            default.cal.conditions$CalTable$DropTree
        }
    } else if(!"DropTree" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$DropTree
    } 
    
    skipdrop <- if("SkipDrop" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Dart"){
            as.character(imported.cal.conditions$CalTable$SkipDrop[1])
        } else if(!cal.condition==8 | !cal.condition==9 | xgbtype!="Dart"){
            default.cal.conditions$CalTable$SkipDrop
        }
    } else if(!"DropTree" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$SkipDrop
    }  
    
    
    xgbalpha <- if("xgbAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Linear"){
            as.character(imported.cal.conditions$CalTable$xgbAlpha[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbAlpha[1])
        }
    } else if(!"xgbAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbAlpha
    }
    
    xgbgamma <- if("xgbGamma" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.character(imported.cal.conditions$CalTable$xgbGamma[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbGamma[1])
        }
    } else if(!"xgbGamma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbGamma
    }
    
    xgbeta <- if("xgbEta" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbEta[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbEta[1])
        }
    } else if(!"xgbEta" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbEta
    }
    
    xgblambda <- if("xgbLambda" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype=="Linear"){
            as.character(imported.cal.conditions$CalTable$xgbLambda[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbLambda[1])
        }
    } else if(!"xgbLambda" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbLambda
    }
    
    xgbsubsample <- if("xgbSubSample" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.character(imported.cal.conditions$CalTable$xgbSubSample[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbSubSample[1])
        }
    } else if(!"xgbSubSample" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbSubSample
    }
    
    xgbcolsample <- if("xgbColSample" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.character(imported.cal.conditions$CalTable$xgbColSample[1])
        } else if(!cal.condition==8 | !cal.condition==9){
            as.character(imported.cal.conditions$CalTable$xgbColSample[1])
        }
    } else if(!"xgbColSample" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbColSample
    }
    
    xgbminchild <- if("xgbMinChild" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMinChild[1]))
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMinChild[1]))
        }
    } else if(!"xgbMinChild" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbMinChild
    }

    xgbmaxdeltastep <- if("xgbMaxDeltaStep" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMaxDeltaStep[1]))
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbMaxDeltaStep[1]))
        }
    } else if(!"xgbMaxDeltaStep" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbMaxDeltaStep
    }

    # BART's alpha was read from xgbAlpha before it had its own setting, so elements saved as BART keep that value (limited to bartMachine's 0-1 range); others start at bartMachine's 0.95.
    bartalpha <- if("bartAlpha" %in% colnames(imported.cal.conditions$CalTable)){
        as.character(imported.cal.conditions$CalTable$bartAlpha[1])
    } else if(isTRUE(cal.condition %in% c(10, 11)) && identical(as.character(xgbtype), "Tree")){
        legacy <- pmin(pmax(as.numeric(unlist(strsplit(as.character(xgbalpha), "-"))), 0.05), 0.99)
        paste0(legacy[1], "-", legacy[length(legacy)])
    } else {
        "0.95-0.95"
    }

    # Calibrations saved before the Preprocess setting existed trained without preprocessing.
    preprocess <- if("Preprocess" %in% colnames(imported.cal.conditions$CalTable)){
        preprocessSetting(imported.cal.conditions$CalTable$Preprocess[1])
    } else {
        "None"
    }

    xgbscaleposweight <- if("xgbScalePosWeight" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==8 | cal.condition==9 && xgbtype!="Linear"){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbScalePosWeight[1]))
        } else if(!cal.condition==8 | !cal.condition==9){
            as.numeric(as.character(imported.cal.conditions$CalTable$xgbScalePosWeight[1]))
        }
    } else if(!"xgbScalePosWeight" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$xgbScalePosWeight
    }
    
    bartk <- if("bartK" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            # The k slider is a percentage that training maps through dnorminv(), so the stored setting is restored rather than the tuned k.
            as.character(imported.cal.conditions$CalTable$bartK[1])
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartK[1])
        }
    } else if(!"bartK" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartK
    }
    
    bartbeta <- if("bartBeta" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            paste0(calList[[element]][[2]]$bestTune$beta, "-", calList[[element]][[2]]$bestTune$beta)
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartBeta[1])
        }
    } else if(!"bartBeta" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartBeta
    }
    
    bartnu <- if("bartNu" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==10 | cal.condition==11 && xgbtype=="Tree"){
            paste0(calList[[element]][[2]]$bestTune$nu, "-", calList[[element]][[2]]$bestTune$nu)
        } else if(!cal.condition==10 | !cal.condition==11){
            as.character(imported.cal.conditions$CalTable$bartNu[1])
        }
    } else if(!"bartNu" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$bartNu
    }
    
    svmc <- if("svmC" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if("C" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$C, "-", calList[[element]][[2]]$bestTune$C)
            } else {
                as.character(imported.cal.conditions$CalTable$svmC[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmC[1])
        }
    } else if(!"svmC" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmC
    }
    
    svmdegree <- if("svmDegree" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13 && xgbtype=="Polynomial"){
            if("degree" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$degree, "-", calList[[element]][[2]]$bestTune$degree)
            } else {
                as.character(imported.cal.conditions$CalTable$svmDegree[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmDegree[1])
        }
    } else if(!"svmDegree" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmDegree
    }
    
    svmscale <- if("svmScale" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13 && xgbtype=="Polynomial"){
            if("scale" %in% names(calList[[element]][[2]]$bestTune)){
                paste0(calList[[element]][[2]]$bestTune$scale, "-", calList[[element]][[2]]$bestTune$scale)
            } else {
                as.character(imported.cal.conditions$CalTable$svmScale[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmScale[1])
        }
    } else if(!"svmScale" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmScale
    }
    
    svmsigma <- if("svmSigma" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if(xgbtype=="Radial" | xgbtype=="Radial Cost" | xgbtype=="Radial Sigma"){
                if("sigma" %in% names(calList[[element]][[2]]$bestTune)){
                    paste0(calList[[element]][[2]]$bestTune$sigma, "-", calList[[element]][[2]]$bestTune$sigma)
                } else {
                    as.character(imported.cal.conditions$CalTable$svmSigma[1])
                }
            } else {
                as.character(imported.cal.conditions$CalTable$svmSigma[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmSigma[1])
        }
    } else if(!"svmSigma" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmSigma
    }
    
    svmlength <- if("svmLength" %in% colnames(imported.cal.conditions$CalTable)){
        if(cal.condition==12 | cal.condition==13){
            if(xgbtype=="Boundrange String"){
                if("length" %in% names(calList[[element]][[2]]$bestTune)){
                    paste0(calList[[element]][[2]]$bestTune$length, "-", calList[[element]][[2]]$bestTune$length)
                } else {
                    as.character(imported.cal.conditions$CalTable$svmLength[1])
                }
            } else {
                as.character(imported.cal.conditions$CalTable$svmLength[1])
            }
        } else if(!cal.condition==12 | !cal.condition==13){
            as.character(imported.cal.conditions$CalTable$svmLength[1])
        }
    } else if(!"svmLength" %in% colnames(imported.cal.conditions$CalTable)){
        default.cal.conditions$CalTable$svmLength
    }
    
    slope.corrections <- if("Slope" %in% names(imported.cal.conditions)){
        if(is.null(imported.cal.conditions$Slope)){
            default.cal.conditions$Slope
        } else if(!is.null(imported.cal.conditions$Slope)){
            as.character(imported.cal.conditions$Slope)
        }
    } else if(!"Slope" %in% names(imported.cal.conditions)){
        default.cal.conditions$Slope
    }
    
    intercept.corrections <- if("Intercept" %in% names(imported.cal.conditions)){
        # An empty selection keeps its stored form: older calibrations saved character(0), which the Lucas-Tooth preps treat as an intercept correction and their models were fit with, while current ones save NULL.
        if(is.null(imported.cal.conditions$Intercept)) NULL else as.character(imported.cal.conditions$Intercept)
    } else if(!"Intercept" %in% names(imported.cal.conditions)){
        default.cal.conditions$Intercept
    }
    # With Time or Total Counts normalization the character(0) form makes the Lucas-Tooth Intensity column constant, so a stored lm that kept an Intensity coefficient was fit without it and reads as NULL.
    if(!is.null(intercept.corrections) && length(intercept.corrections) == 0 && isTRUE(as.numeric(imported.cal.conditions$CalTable$CalType[1]) == 3) &&
       isTRUE(as.numeric(imported.cal.conditions$CalTable$NormType[1]) %in% c(1, 2))){
        stored.model <- tryCatch(calList[[element]][[2]], error=function(e) NULL)
        if(inherits(stored.model, "lm") && "Intensity" %in% names(coef(stored.model)) && !is.na(coef(stored.model)[["Intensity"]])) intercept.corrections <- NULL
    }
    
    standards.used <- if("StandardsUsed" %in% names(imported.cal.conditions)){
        imported.cal.conditions$StandardsUsed
    } else if(!"StandardsUsed" %in% names(imported.cal.conditions)){
        default.cal.conditions$StandardsUsed
    }

    # Coerce StandardsUsed to a logical mask (NA -> TRUE) at import, since some saved calibrations store it as character, list or numeric; any Spectrum names are kept so alignKeep() can match the selection by name rather than position.
    su.names <- names(standards.used)
    if(is.list(standards.used)) standards.used <- unlist(standards.used, use.names = FALSE)
    standards.used <- suppressWarnings(as.logical(standards.used))
    standards.used[is.na(standards.used)] <- TRUE
    if(!is.null(su.names) && length(su.names) == length(standards.used)) names(standards.used) <- su.names

    scale <- if("Scale" %in% names(imported.cal.conditions)){
        imported.cal.conditions$Scale
    } else if(!"Scale" %in% names(imported.cal.conditions)){
        default.cal.conditions$Scale
    }
    # Chemometric tuning columns (cal types 14-21): the trained model's bestTune, else the stored column, else the defaults (older .quants have none of these columns).
    chem_defaults <- c(plsNComp="1-12", cubistCommittees="1-10", cubistNeighbors="0-5",
                       glmnetAlpha="0-1", glmnetLambda="0.001-1", marsPrune="2-12", marsDegree="1-2")
    chem_import <- function(col, tune_name, chem_types){
        stored <- if(col %in% colnames(imported.cal.conditions$CalTable)){
            as.character(imported.cal.conditions$CalTable[[col]][1])
        } else {
            NULL
        }
        if(is.null(stored) || length(stored) == 0 || is.na(stored)) stored <- chem_defaults[[col]]
        bt <- tryCatch(calList[[element]][[2]]$bestTune, error=function(e) NULL)
        if(cal.condition %in% chem_types && !is.null(bt) && tune_name %in% names(bt)){
            v <- as.numeric(bt[[tune_name]])
            if(is.finite(v)) paste0(v, "-", v) else stored
        } else {
            stored
        }
    }
    plsncomp <- chem_import("plsNComp", "ncomp", c(14, 15))
    cubistcommittees <- chem_import("cubistCommittees", "committees", c(16, 17))
    cubistneighbors <- chem_import("cubistNeighbors", "neighbors", c(16, 17))
    glmnetalpha <- chem_import("glmnetAlpha", "alpha", c(18, 19))
    glmnetlambda <- chem_import("glmnetLambda", "lambda", c(18, 19))
    marsprune <- chem_import("marsPrune", "nprune", c(20, 21))
    marsdegree <- chem_import("marsDegree", "degree", c(20, 21))

    cal.table <- data.frame(
    CalType=cal.condition,
    LineType=line.condition,
    LineStructure=line.structure.condition,
    GausBuffer=gaus.buffer,
    SplitBuffer=split.buffer,
    Deconvolution=deconvolution,
    DeconvolutionSigma=decon.sigma,
    SmoothWidth=smooth.width,
    SmoothAlpha=smooth.alpha,
    SmoothIter=smooth.iter,
    SnipIter=snip.iter,
    Compress=compress.condition,
    Transformation=transformation.condition,
    EnergyRange=energyrange.condition,
    NormType=norm.condition,
    Min=norm.min,
    Max=norm.max,
    ComptonType=compton.type,
    LTCross=lt.cross,
    LTWeight=lt.weight,
    DepTrans=dependent.transformation,
    ForestTry=foresttry,
    ForestMetric=forestmetric,
    ForestTC=foresttrain,
    ForestNumber=forestnumber,
    CVRepeats=cvrepeats,
    ForestTrees=foresttrees,
    NeuralHL=neuralhiddenlayers,
    NeuralHU=neuralhiddenunits,
    NeuralWD=neuralweightdecay,
    NeuralMI=neuralmaxiterations,
	TreeMethod=treemethod,
    TreeDepth=treedepth,
    DropTree=droptree,
    SkipDrop=skipdrop,
    xgbType=xgbtype,
    xgbAlpha=xgbalpha,
    xgbGamma=xgbgamma,
    xgbEta=xgbeta,
    xgbLambda=xgblambda,
    xgbSubSample=xgbsubsample,
    xgbColSample=xgbcolsample,
    xgbMinChild=xgbminchild,
	xgbMaxDeltaStep=xgbmaxdeltastep,
	xgbScalePosWeight=xgbscaleposweight,
    bartK=bartk,
    bartBeta=bartbeta,
    bartNu=bartnu,
    svmC=svmc,
    svmDegree=svmdegree,
    svmScale=svmscale,
    svmSigma=svmsigma,
    svmLength=svmlength,
    plsNComp=plsncomp,
    cubistCommittees=cubistcommittees,
    cubistNeighbors=cubistneighbors,
    glmnetAlpha=glmnetalpha,
    glmnetLambda=glmnetlambda,
    marsPrune=marsprune,
    marsDegree=marsdegree,
    Preprocess=preprocess,
    bartAlpha=bartalpha,
    stringsAsFactors=FALSE)
    
    if(temp==TRUE){
        cal.table$Delete <- TRUE
    }
    
    cal.mode.list <- list(CalTable=cal.table, Slope=slope.corrections, Intercept=intercept.corrections, StandardsUsed=standards.used, Scale=scale)
    return(cal.mode.list)
}

calPre <- function(element.model.list, element, temp, env.strip=TRUE, xgb_raw=FALSE, xgb_unserialize=FALSE){
    
    temp.list <- list(element.model.list)
    names(temp.list) <- element
        
        # Refresh the XGBoost raw copy from the booster (as UBJSON, see xgbBoosterRaw), keeping the stored copy when this xgboost can't save the booster.
        if(xgb_raw==TRUE && isTRUE(suppressWarnings(as.numeric(as.character(element.model.list[[1]]$CalTable$CalType)[1])) %in% c(8, 9))){
            model <- if("Model" %in% names(element.model.list)) element.model.list$Model else element.model.list[[2]]
            model.raw <- xgbBoosterRaw(tryCatch(model$finalModel, error=function(e) NULL))
            if(!is.null(model.raw)) element.model.list$rawModel <- model.raw
        }
        
        if(xgb_unserialize==TRUE){
            if(element.model.list[[1]]$CalTable$CalType==8 | element.model.list[[1]]$CalTable$CalType==9){
                    if("rawModel" %in% names(element.model.list)){
                        element.model.list$Model$finalModel$raw <- element.model.list$rawModel
                    }
            }
        }
        
        new.element.model.list <- if(!"Model" %in% names(element.model.list)){
            tryCatch(
            list(Parameters=importCalConditions(element=element,
                    calList=temp.list, temp=temp),
                    Model=element.model.list[[2]])
                    , error=function(e) NULL)
        } else if("Model" %in% names(element.model.list)){
            tryCatch(
            list(Parameters=importCalConditions(element=element,
                    calList=temp.list, temp=temp),
                    Model=element.model.list$Model)
                    , error=function(e) NULL)
        }
        
        if(is.na(new.element.model.list$Parameters$CalTable$LineType[1])){
            new.element.model.list$Parameters$CalTable$LineType[1] <- "Narrow"
        }
        
        if(is.na(new.element.model.list$Parameters$CalTable$LineStructure[1])){
                if(element %in% spectralLines){
                    new.element.model.list$Parameters$CalTable$LineStructure[1] <- "sum"
                } else if(!element %in% spectralLines){
                    new.element.model.list$Parameters$CalTable$LineStructure[1] <- "mean"
                }
            
        }
        
        if("rawModel" %in% names(element.model.list)){
            new.element.model.list$rawModel <- element.model.list$rawModel
        }
        
        if("ValidationSet" %in% names(element.model.list)){
            new.element.model.list$ValidationSet <- element.model.list$ValidationSet
        }
        
        if("Backup" %in% names(element.model.list)){
            new.element.model.list$Backup <- element.model.list$Backup
        }
        
        if("Score" %in% names(element.model.list)){
            new.element.model.list$Score <- element.model.list$Score
        }
        
        if("SystemicAdjust" %in% names(element.model.list)){
            new.element.model.list$SystemicAdjust <- element.model.list$SystemicAdjust
        }
        
        if("Table" %in% names(element.model.list)){
            new.element.model.list$Table <- element.model.list$Table
        }

        # importCalConditions rebuilds Parameters from the CalTable, so the line-intensity version the model was fitted on is carried over here; models without it predate the split-window fix (see splitLineRefitElements).
        if(is.list(new.element.model.list$Parameters) && !is.null(element.model.list[[1]]$LineAlgorithm)){
            new.element.model.list$Parameters$LineAlgorithm <- element.model.list[[1]]$LineAlgorithm
        }

        #if(!"Scale" %in% names(element.model.list[[1]])){
        #    element.model.list[[1]][["Scale"]] <- list(Min=0, Max=1)
        #}
                
        if(nrow(new.element.model.list$Parameters$CalTable)>1){
            new.element.model.list$Parameters$CalTable <- new.element.model.list$Parameters$CalTable[!duplicated(new.element.model.list$Parameters$CalTable), ]
        }
        
        if(env.strip==TRUE){
            new.element.model.list$Model <- strip_env(new.element.model.list$Model)
        }
            
    return(new.element.model.list)
        
}

all_slopes <- function(calibration){
    slope_list <- list()
    for(i in names(calibration$calList)){
        slope_list[[i]] <- calibration$calList[[i]]$Parameters$Slope
    }
    intercept_list <- list()
    for(i in names(calibration$calList)){
        intercept_list[[i]] <- calibration$calList[[i]]$Parameters$Intercept
    }
    elements <- names(calibration$calList)
    
    unique(unlist(list(elements, slope_list, intercept_list)))
}

intensity_fix <- function(calibration, keep_labels=TRUE){

    slopes <- all_slopes(calibration)
    slope_list <- slopes[!slopes %in% c("Baseline", "Total")]
    intensity_names <- names(calibration$Intensities)

    missing_elements <- slope_list[!slope_list %in% intensity_names]
    variables <- c(intensity_names, missing_elements)
    variable_elements <- variables[variables %in% spectralLines]
    variable_custom <- variables[!variables %in% c(spectralLines, "Spectrum")]

    if(length(variable_elements)>0){
        element.frame <- data.frame(elements=variable_elements, order=atomic_order_vector(variable_elements))
        organized_elements <- as.vector(element.frame[order(element.frame$order),]$elements)
        
        if(keep_labels==FALSE){
            if(length(missing_elements>=1)){
                calibration$Intensities <- narrowLineTable(spectra=calibration$Spectra, definition.table=calibration$Definitions, elements=c(organized_elements, variable_custom))[,-1]
                calibration$WideIntensities <- wideLineTable(spectra=calibration$Spectra, definition.table=calibration$Definitions, elements=c(organized_elements, variable_custom))[,-1]

            }
        } else if(keep_labels==TRUE){
            if(length(missing_elements>=1)){
                calibration$Intensities <- narrowLineTable(spectra=calibration$Spectra, definition.table=calibration$Definitions, elements=c(organized_elements, variable_custom))
                calibration$WideIntensities <- wideLineTable(spectra=calibration$Spectra, definition.table=calibration$Definitions, elements=c(organized_elements, variable_custom))

            }
        }
        
    }
    

    return(calibration)
}

# File extensions stripped from spectrum names, matched only as the trailing extension so a name that merely contains one is left intact.
.file_extensions <- c(".pdz", ".PDZ", ".csv", ".CSV", ".spt", ".mca", ".spx", ".spe")
.file_extension_pattern <- paste0("\\.(", paste(substring(.file_extensions, 2), collapse="|"), ")$")

spectrumNameSingle <- function(spectrum_name){
    sub(.file_extension_pattern, "", spectrum_name)
}

spectrumNameVector <- function(spectrum_vector){
    # Long-format spectra columns repeat a few names over many rows, so clean each unique name once and map back.
    x <- as.character(spectrum_vector)
    u <- unique(x)
    cleaned <- sub(.file_extension_pattern, "", u)
    cleaned[match(x, u)]
}

# Older calibrations can hold a mangled twin row, carrying the values, for each spectrum whose name contains an extension-like substring. Fold each twin into its real spectrum's row, filling only blank cells (NA, or 0 for numbers), then drop it; a twin with no real row is renamed instead, and one that two real names could have produced is left alone. Used by calRDS.
foldLegacySpectrumTwins <- function(df, spectra, col = "Spectrum"){
    if (!is.data.frame(df) || !(col %in% names(df)) || !length(spectra)) return(df)
    spectra <- unique(as.character(spectra))
    # Only names with an extension token after some character can have a mangled twin, and the legacy mgsub pass is slow, so run it on those candidates only.
    cand <- grepl(paste0(".(", paste(substring(.file_extensions, 2), collapse = "|"), ")"), spectra)
    if (!any(cand)) return(df)
    legacy <- spectra
    legacy[cand] <- tryCatch(make.names(mgsub::mgsub(spectra[cand], .file_extensions, rep("", length(.file_extensions))), unique = FALSE),
                             error = function(e) spectra[cand])   # legacy unanchored stripping, used only to recognise twins
    foldable <- legacy != spectra & !(legacy %in% spectra) & !(legacy %in% legacy[duplicated(legacy)])
    if (!any(foldable)) return(df)
    nm <- as.character(df[[col]])
    drop <- integer(0)
    for (i in which(foldable)) {
        twin <- which(nm == legacy[i]); if (!length(twin)) next
        real <- which(nm == spectra[i])
        if (!length(real)) {                       # only the twin was saved: it simply takes the real name
            df[[col]][twin[1]] <- spectra[i]
            drop <- c(drop, twin[-1])
            next
        }
        for (cc in setdiff(names(df), col)) {
            v <- df[[cc]][real[1]]
            if (is.na(v) || (is.numeric(v) && v == 0)) df[[cc]][real[1]] <- df[[cc]][twin[1]]
        }
        drop <- c(drop, twin)
    }
    if (length(drop)) df <- df[-drop, , drop = FALSE]
    df
}

# Older PDZ imports keyed SpectraMetadata by Shiny's upload index ("0", "1", ...), the temp-file name the old reader took the name from, instead of by spectrum, so its LiveTime matched no spectrum and E1 could not use it. The rows are in upload order and the spectra were saved sorted by name, so they are paired by position only when that is provably right: the stored CPS are counts / LiveTime, so every spectrum's CPS x LiveTime must come back as whole counts. Otherwise the table is returned unchanged and the deconvolution uses the batch-median live time. Used by calRDS; a no-op for metadata keyed by spectrum name.
repairIndexedSpectraMetadata <- function(md, spectra, spectra_names = unique(as.character(spectra$Spectrum))){
    if (!is.data.frame(md) || !nrow(md) || !all(c("Spectrum", "LiveTime") %in% names(md))) return(md)
    if (!is.data.frame(spectra) || !all(c("Spectrum", "CPS") %in% names(spectra))) return(md)
    ids <- as.character(md$Spectrum)
    if (!all(grepl("^[0-9]+$", ids)) || any(ids %in% spectra_names) || length(spectra_names) != nrow(md)) return(md)
    upload <- md[order(as.integer(ids)), , drop = FALSE]
    lt <- suppressWarnings(as.numeric(upload$LiveTime))
    if (!all(is.finite(lt) & lt > 0)) return(md)
    # Split the non-zero channels once, because the long-format Spectra column can run to millions of rows.
    cps <- suppressWarnings(as.numeric(spectra$CPS))
    nz <- which(is.finite(cps) & cps > 0)
    by_spectrum <- split(cps[nz], factor(as.character(spectra$Spectrum[nz]), levels = spectra_names))
    whole_counts <- vapply(seq_along(spectra_names), function(i){
        x <- by_spectrum[[i]] * lt[i]
        length(x) > 0 && stats::median(abs(x - round(x))) < 1e-3
    }, logical(1))
    if (!all(whole_counts)) return(md)
    upload$Spectrum <- spectra_names
    rownames(upload) <- NULL
    upload
}

# Helper to normalize spectrum names in a data frame column
normalizeSpectrumColumn <- function(df, col = "Spectrum") {
    if (!is.null(df) && col %in% names(df)) {
        # Same unique-then-map trick for make.names as for spectrumNameVector.
        x <- as.character(df[[col]])
        u <- unique(x)
        cleaned <- make.names(spectrumNameVector(u), unique = FALSE)
        df[[col]] <- cleaned[match(x, u)]
    }
    df
}

# Ensure the calibration has a Values table, creating a minimal one (Include, Spectrum) if missing, and add any missing `elements` columns as NA.
ensureValuesTable <- function(Calibration, elements = NULL) {
    spec_names <- unique(Calibration$Spectra$Spectrum)

    if (is.null(Calibration$Values) || !is.data.frame(Calibration$Values)) {
        # Create new Values table
        Calibration$Values <- data.frame(
            Include = rep(TRUE, length(spec_names)),
            Spectrum = spec_names,
            stringsAsFactors = FALSE
        )
    }

    # Add element columns if specified and not already present
    if (!is.null(elements) && length(elements) > 0) {
        for (el in elements) {
            if (!el %in% names(Calibration$Values)) {
                Calibration$Values[[el]] <- NA_real_
            }
        }
    }

    Calibration
}

# Helper to ensure OtherSpectraStuff exists in calibration
ensureOtherSpectraStuff <- function(Calibration, force_create = FALSE) {
    if (force_create || !"OtherSpectraStuff" %in% names(Calibration)) {
        Calibration$OtherSpectraStuff <- totalCountsGen(Calibration$Spectra)
        if ("Deconvoluted" %in% names(Calibration) &&
            "Baseline" %in% names(Calibration$Deconvoluted$Areas)) {
            Calibration$OtherSpectraStuff <- merge(
                Calibration$OtherSpectraStuff,
                Calibration$Deconvoluted$Areas[, c("Spectrum", "Baseline")],
                by = "Spectrum", all = TRUE, sort = TRUE
            )
        }
    }
    Calibration
}

# Rebuild the intensity tables (all six by default, or the subset in `tables`), in parallel across tables when allowed and worthwhile.
rebuildIntensityTables <- function(Calibration, elements, allowParallel,
                                   tables = c("Intensities", "IntensitiesSplit", "IntensitiesFirst",
                                              "IntensitiesSecond", "WideIntensities", "WideIntensitiesSplit")) {
    if (length(tables) == 0) return(Calibration)

    other <- Calibration$OtherSpectraStuff
    spectra <- Calibration$Spectra
    defs <- Calibration$Definitions
    gaus_buf <- Calibration$LineDefaults$GausBuffer
    split_buf <- Calibration$LineDefaults$SplitBuffer

    # Parallelize across tables only when requested, off Windows (mclapply forks), and with at least four cores and two tables.
    n_cores <- as.numeric(my.cores)
    use_outer_parallel <- allowParallel && get_os() != "windows" &&
                          n_cores >= 4 && length(tables) >= 2

    if (use_outer_parallel) {
        # When parallelizing at outer level, disable inner parallelism to avoid oversubscription
        outer_cores <- min(length(tables), n_cores)

        all_tasks <- list(
            Intensities          = function() narrowLineTable(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = FALSE),
            IntensitiesSplit     = function() narrowLineTableSplit(spectra, defs, elements, split_buffer = split_buf, allowParallel = FALSE),
            IntensitiesFirst     = function() narrowLineTableFirst(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = FALSE),
            IntensitiesSecond    = function() narrowLineTableSecond(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = FALSE),
            WideIntensities      = function() wideLineTable(spectra, defs, elements, allowParallel = FALSE),
            WideIntensitiesSplit = function() wideLineTableSplit(spectra, defs, elements, split_buffer = split_buf, allowParallel = FALSE)
        )
        tasks <- all_tasks[tables]
        results <- parallel::mclapply(tasks, function(f) f(), mc.cores = outer_cores)

        for (name in names(results)) {
            Calibration[[name]] <- merge(results[[name]], other, by = "Spectrum")
        }
    } else {
        # Sequential over tables; each builder can still parallelize across elements.
        all_tasks <- list(
            Intensities          = function() narrowLineTable(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = allowParallel),
            IntensitiesSplit     = function() narrowLineTableSplit(spectra, defs, elements, split_buffer = split_buf, allowParallel = allowParallel),
            IntensitiesFirst     = function() narrowLineTableFirst(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = allowParallel),
            IntensitiesSecond    = function() narrowLineTableSecond(spectra, defs, elements, gaus_buffer = gaus_buf, allowParallel = allowParallel),
            WideIntensities      = function() wideLineTable(spectra, defs, elements, allowParallel = allowParallel),
            WideIntensitiesSplit = function() wideLineTableSplit(spectra, defs, elements, split_buffer = split_buf, allowParallel = allowParallel)
        )
        for (name in tables) {
            Calibration[[name]] <- merge(all_tasks[[name]](), other, by = "Spectrum")
        }
    }

    Calibration
}

# Normalize the Spectrum column of existing intensity tables and build any missing ones; building needs Definitions and a non-empty `elements`, otherwise missing tables are left absent.
ensureIntensityTables <- function(Calibration, elements, allowParallel) {
    intensity_tables <- c("Intensities", "IntensitiesSplit", "IntensitiesFirst",
                          "IntensitiesSecond", "WideIntensities", "WideIntensitiesSplit")

    for (tbl in intensity_tables) {
        if (tbl %in% names(Calibration)) {
            Calibration[[tbl]] <- normalizeSpectrumColumn(Calibration[[tbl]])
        }
    }

    missing_tables <- setdiff(intensity_tables, names(Calibration))
    if (length(missing_tables) == 0) return(Calibration)

    have_defs <- !is.null(Calibration$Definitions) &&
                 is.data.frame(Calibration$Definitions) &&
                 nrow(Calibration$Definitions) > 0 &&
                 any(nzchar(as.character(Calibration$Definitions$Name)))
    if (!have_defs || length(elements) == 0) return(Calibration)

    Calibration <- ensureOtherSpectraStuff(Calibration)
    rebuildIntensityTables(Calibration, elements, allowParallel, tables = missing_tables)
}

# Verify-then-repair for the intensity tables on calibration load: saved calibrations usually already hold current tables, so each table is checked and only failures are rebuilt.
# 1. Structural check: the table covers the element set and exactly the (possibly filtered) spectrum set.
# 2. Spot check: one element line is recomputed with the table's own builder and compared to the stored column, so a table saved under different line settings is rebuilt.
# 3. Custom (non-spectral-line) columns are recomputed cheaply, as a rebuild would.
# 4. Missing OtherSpectraStuff columns (Total/Baseline) are merged in.
# A table failing 1 or 2 is rebuilt in full.
repairIntensityTables <- function(Calibration, elements, allowParallel){
    tables <- c("Intensities", "IntensitiesSplit", "IntensitiesFirst",
                "IntensitiesSecond", "WideIntensities", "WideIntensitiesSplit")
    other <- Calibration$OtherSpectraStuff
    other_cols <- if(is.data.frame(other)) setdiff(names(other), "Spectrum") else character(0)
    spec_set <- sort(unique(as.character(Calibration$Spectra$Spectrum)))
    spectra <- Calibration$Spectra
    defs <- Calibration$Definitions
    gaus_buf <- Calibration$LineDefaults$GausBuffer
    split_buf <- Calibration$LineDefaults$SplitBuffer

    line_elements <- elements[elements %in% spectralLines]
    custom_elements <- elements[!elements %in% spectralLines]
    # Spot lines: the first line, plus the first L-, M- or K-beta line, since LINE_INTENSITY_ALGORITHM 2 changed the split windows of those series but not K-alpha; a split table saved before that fix fails the second check and is rebuilt.
    series_lines <- line_elements[grepl("\\.(L\\.alpha|L\\.beta|M\\.line|K\\.beta)$", line_elements)]
    spot <- unique(c(head(line_elements, 1), head(series_lines, 1)))
    if(length(spot) == 0) spot <- NULL

    builders <- list(
        Intensities          = function(el) narrowLineTable(spectra, defs, el, gaus_buffer = gaus_buf, allowParallel = FALSE),
        IntensitiesSplit     = function(el) narrowLineTableSplit(spectra, defs, el, split_buffer = split_buf, allowParallel = FALSE),
        IntensitiesFirst     = function(el) narrowLineTableFirst(spectra, defs, el, gaus_buffer = gaus_buf, allowParallel = FALSE),
        IntensitiesSecond    = function(el) narrowLineTableSecond(spectra, defs, el, gaus_buffer = gaus_buf, allowParallel = FALSE),
        WideIntensities      = function(el) wideLineTable(spectra, defs, el, allowParallel = FALSE),
        WideIntensitiesSplit = function(el) wideLineTableSplit(spectra, defs, el, split_buffer = split_buf, allowParallel = FALSE)
    )

    needs_rebuild <- character(0)
    for(tbl in tables){
        tab <- Calibration[[tbl]]
        ok <- is.data.frame(tab) && "Spectrum" %in% names(tab) &&
              all(elements %in% names(tab)) &&
              identical(sort(unique(as.character(tab$Spectrum))), spec_set) &&
              nrow(tab) == length(spec_set)
        if(!ok){
            needs_rebuild <- c(needs_rebuild, tbl)
            next
        }
        tab <- tab[order(as.character(tab$Spectrum)), , drop = FALSE]

        # recompute the spot line and the custom columns with this table's builder
        probe_cols <- c(spot, custom_elements)
        probe <- if(length(probe_cols) > 0) tryCatch(builders[[tbl]](probe_cols), error = function(e) NULL) else NULL
        if(length(probe_cols) > 0 && (is.null(probe) || !"Spectrum" %in% names(probe))){
            needs_rebuild <- c(needs_rebuild, tbl)
            next
        }
        if(!is.null(probe)){
            probe <- probe[order(as.character(probe$Spectrum)), , drop = FALSE]
            if(!is.null(spot)){
                same <- all(vapply(spot, function(s) isTRUE(all.equal(as.numeric(tab[[s]]), as.numeric(probe[[s]]),
                                                                       tolerance = 1e-6, check.attributes = FALSE)), logical(1)))
                if(!same){
                    needs_rebuild <- c(needs_rebuild, tbl)
                    next
                }
            }
            for(cn in intersect(custom_elements, names(probe))){
                tab[[cn]] <- probe[[cn]]
            }
        }

        missing_other <- setdiff(other_cols, names(tab))
        if(length(missing_other) > 0){
            tab <- merge(tab, other[, c("Spectrum", missing_other), drop = FALSE], by = "Spectrum")
        }
        Calibration[[tbl]] <- tab
    }
    if(length(needs_rebuild) > 0){
        Calibration <- rebuildIntensityTables(Calibration, elements, allowParallel, tables = needs_rebuild)
    }
    Calibration
}

# Helper to sort and align Values/Spectra
sortAlignCalibration <- function(Calibration) {
    Calibration$Values <- Calibration$Values[order(Calibration$Values$Spectrum), ]
    Calibration$Spectra <- Calibration$Spectra[order(Calibration$Spectra$Spectrum, Calibration$Spectra$Energy), ]
    # Keep only matching spectra
    spec_names <- unique(Calibration$Spectra$Spectrum)
    val_names <- unique(Calibration$Values$Spectrum)
    Calibration$Values <- Calibration$Values[Calibration$Values$Spectrum %in% spec_names, ]
    Calibration$Spectra <- Calibration$Spectra[Calibration$Spectra$Spectrum %in% val_names, ]
    Calibration
}

# Calibrations saved before the training seed was stored applied an unnamed StandardsUsed by position over the element's standards with values, sorted by Spectrum. Tag those masks so the app reads them that way, which still holds after the file is saved again with a seed.
tagSortedStandardsUsed <- function(Calibration){
    if(!is.null(Calibration$RandomizeSeed) || !is.list(Calibration$calList)) return(Calibration)
    for(element in names(Calibration$calList)){
        su <- tryCatch(Calibration$calList[[element]][[1]]$StandardsUsed, error=function(e) NULL)
        if(!is.null(su) && is.null(names(su))) attr(Calibration$calList[[element]][[1]]$StandardsUsed, "order") <- "sorted"
    }
    Calibration
}

calRDS <- function(calibration.directory=NULL, Calibration=NULL, null.strip=TRUE, env.strip=TRUE, temp=FALSE, extensions=FALSE, xgb_raw=FALSE, xgb_unserialize=FALSE, sort=FALSE, deconvolution=TRUE, rebuild=FALSE, build=FALSE, elements=NULL, allowParallel=TRUE){
    if(is.null(Calibration)){
        Calibration <- readRDS(calibration.directory)
    }

    # Normalize spectrum names across all tables
    Calibration$Spectra <- normalizeSpectrumColumn(Calibration$Spectra)

    # With build=TRUE, create a minimal Values table from Spectra if missing and add any missing `elements` columns.
    if(build){
        Calibration <- ensureValuesTable(Calibration, elements = elements)
    }

    Calibration$Values <- normalizeSpectrumColumn(Calibration$Values)
    # Fold older .quant files' mangled-name twin rows back into their real spectra (see foldLegacySpectrumTwins), using unique names because the long-format Spectra column can run to millions of rows.
    spectra_names <- unique(as.character(Calibration$Spectra$Spectrum))
    Calibration$Values <- foldLegacySpectrumTwins(Calibration$Values, spectra_names)
    # Re-key older PDZ imports' index-named SpectraMetadata to the spectrum names, before any sort, so its LiveTime reaches the deconvolution and E1 (see repairIndexedSpectraMetadata).
    if (is.data.frame(Calibration$SpectraMetadata)) {
        Calibration$SpectraMetadata <- repairIndexedSpectraMetadata(Calibration$SpectraMetadata, Calibration$Spectra, spectra_names)
    }

    # Normalize deconvoluted tables
    if ("Deconvoluted" %in% names(Calibration)) {
        Calibration$Deconvoluted$Areas <- normalizeSpectrumColumn(Calibration$Deconvoluted$Areas)
        Calibration$Deconvoluted$Spectra <- normalizeSpectrumColumn(Calibration$Deconvoluted$Spectra)
        if ("Baseline" %in% names(Calibration$Deconvoluted)) {
            Calibration$Deconvoluted$Baseline <- normalizeSpectrumColumn(Calibration$Deconvoluted$Baseline)
        }
    }

    # Elements are the passed `elements` if given, else the Values columns other than Include and Spectrum.
    elements <- if(!is.null(elements) && length(elements) > 0) {
        elements
    } else if(!is.null(Calibration$Values)) {
        names(Calibration$Values)[!names(Calibration$Values) %in% c("Include", "Spectrum")]
    } else {
        character(0)
    }

    # LineDefaults must be set before any intensity table is built, because the narrow and wide line builders read GausBuffer/SplitBuffer from it.
    if(!"LineDefaults" %in% names(Calibration)){
        Calibration$LineDefaults <- list(GausBuffer=0.02, SplitBuffer=0.1)
    }

    # Normalize any existing intensity tables and build any that are missing
    Calibration <- ensureIntensityTables(Calibration, elements, allowParallel)
    for (tbl in c("Intensities", "IntensitiesSplit", "IntensitiesFirst", "IntensitiesSecond", "WideIntensities", "WideIntensitiesSplit")) {
        if (tbl %in% names(Calibration)) Calibration[[tbl]] <- foldLegacySpectrumTwins(Calibration[[tbl]], spectra_names)
    }


    if("Deconvoluted" %in% names(Calibration)){
        if(!"Parameters" %in% names(Calibration$Deconvoluted)){
            Calibration$Deconvoluted$Parameters <- list(SmoothWidth=5, SmoothAlpha=2.5, DefaultSigma=0.07, SmoothIter=20, SnipIter=20)
        }
        if("Parameters" %in% names(Calibration$Deconvoluted)){
            if("Width" %in% names(Calibration$Deconvoluted$Parameters)){
                old_param <- Calibration$Deconvoluted$Parameters
                Calibration$Deconvoluted$Parameters <- list(SmoothWidth=old_param$Width, SmoothAlpha=old_param$Alpha, DefaultSigma=old_param$DefaultSigma, SmoothIter=old_param$SmoothIter, SnipIter=old_param$SnipIter)
            }
        }
    }

    # Backward compatibility: default Beam to "1" for old calibrations without beam info
    if(!"Beam" %in% names(Calibration)){
        Calibration$Beam <- "1"
    }

    if(rebuild==TRUE){
        Calibration <- sortAlignCalibration(Calibration)
        # Run deconvolution
        cores <- if (allowParallel) as.numeric(my.cores) else 1
        Calibration$Deconvoluted <- tryCatch(
            spectra_gls_deconvolute(Calibration$Spectra, cores = cores),
            error = function(e) spectra_gls_deconvolute(Calibration$Spectra, cores = 1)
        )
        Calibration <- ensureOtherSpectraStuff(Calibration, force_create = TRUE)
        if(length(elements) > 0){
            Calibration <- rebuildIntensityTables(Calibration, elements, allowParallel)
        }
    }

    # build=TRUE: fill out missing structures without overwriting existing data
    if(build==TRUE && rebuild==FALSE){
        # Sort/align if needed (safe operation that doesn't destroy data)
        Calibration <- sortAlignCalibration(Calibration)

        # Run deconvolution only if missing
        if(!"Deconvoluted" %in% names(Calibration)){
            cores <- if (allowParallel) as.numeric(my.cores) else 1
            Calibration$Deconvoluted <- tryCatch(
                spectra_gls_deconvolute(Calibration$Spectra, cores = cores),
                error = function(e) spectra_gls_deconvolute(Calibration$Spectra, cores = 1)
            )
        }

        # Ensure OtherSpectraStuff exists (creates if missing)
        Calibration <- ensureOtherSpectraStuff(Calibration)

        # Build intensity tables only if missing and there are elements to process
        if(!"Intensities" %in% names(Calibration) && length(elements) > 0){
            Calibration <- rebuildIntensityTables(Calibration, elements, allowParallel)
        }
    }

    if(sort==TRUE){
        Calibration <- sortAlignCalibration(Calibration)
        Calibration <- ensureOtherSpectraStuff(Calibration)
        if(length(elements) > 0){
            Calibration <- repairIntensityTables(Calibration, elements, allowParallel)
        }
    }

    if(deconvolution==TRUE && !"Deconvoluted" %in% names(Calibration)){
        cores <- if (allowParallel) as.numeric(my.cores) else 1
        Calibration$Deconvoluted <- tryCatch(
            spectra_gls_deconvolute(Calibration$Spectra, cores = cores),
            error = function(e) spectra_gls_deconvolute(Calibration$Spectra, cores = 1)
        )
    }

    # Ensure OtherSpectraStuff exists
    Calibration <- ensureOtherSpectraStuff(Calibration)
    
    tryCatch(if(Calibration$FileType=="Spectra"){Calibration$FileType <- "CSV"}, error=function(e) NULL)
    
    
    Calibration$Notes <- if(!is.null(Calibration[["Notes"]])){
        paste0(Calibration[["Notes"]], " Updated on ", Sys.time())
    } else if(is.null(Calibration[["Notes"]])){
        paste0("Updated on ", Sys.time())
    }
    
    
    if(extensions==TRUE){
        Calibration[["Spectra"]]$Spectrum <- spectrumNameVector(Calibration[["Spectra"]]$Spectrum)
        if(!is.null(Calibration[["Values"]])){
            Calibration[["Values"]]$Spectrum <- spectrumNameVector(Calibration[["Values"]]$Spectrum)
        }
    }

    

    
    if(!is.null(Calibration$Values)) {
        Calibration$Values <- valFrameCheck(Calibration$Values)
    }
    if(!is.null(Calibration$Intensities)) {
        Calibration$Intensities <- intensityFrameCheck(Calibration$Intensities)
    }
    Calibration$Spectra <- spectraCheck(Calibration$Spectra)
    #Calibration$LinePreference <- if(is.null(Calibration$LinePreference)){
    #    "Narrow"
    #} else if(!is.null(Calibration$LinePreference)){
    #    Calibration$LinePreference
    #}
    
    if(null.strip==TRUE){
        null.list <- pbsapply(Calibration$calList, function(x) tryCatch(is.null(x[[2]]), error=function(e) NULL))
        tryCatch(for(i in names(Calibration$calList)){
            if(null.list[i]==TRUE){
                Calibration$calList[[i]] <- NULL
            }
        }, error=function(e) NULL)
        
        null.list2 <- pbsapply(Calibration$calList, function(x) tryCatch(length(x)<=1, error=function(e) NULL))
        tryCatch(for(i in names(Calibration$calList)){
            if(null.list2[i]==TRUE){
                Calibration$calList[[i]] <- NULL
            }
        }, error=function(e) NULL)

    }
    
    if(length(Calibration$calList) > 0){
        element_names <- order_elements(names(Calibration[["calList"]]))
        n_elements <- length(element_names)
        n_cores <- as.numeric(my.cores)

        # Run elements in parallel only when requested and worthwhile; mclapply forks, so not on Windows.
        use_parallel <- allowParallel && get_os() != "windows" && n_elements >= 2 && n_cores >= 2

        if (use_parallel) {
            outer_cores <- min(n_elements, n_cores)
            cal_list <- Calibration[["calList"]]

            calpre_list <- parallel::mclapply(element_names, function(x) {
                calPre(element = x, element.model.list = cal_list[[x]],
                       temp = temp, env.strip = env.strip,
                       xgb_raw = xgb_raw, xgb_unserialize = xgb_unserialize)
            }, mc.cores = outer_cores)

            names(calpre_list) <- element_names
            calpre <- calpre_list
        } else {
            # Sequential processing (Windows or few elements)
            calpre <- list()
            for(x in element_names){
                calpre[[x]] <- calPre(element = x, element.model.list = Calibration[["calList"]][[x]],
                                      temp = temp, env.strip = env.strip,
                                      xgb_raw = xgb_raw, xgb_unserialize = xgb_unserialize)
            }
        }

        Calibration$calList <- calpre

        # XGBoost boosters saved under a different xgboost release are rebuilt from their rawModel copy where this xgboost can read it. Done here in the main process, since OpenMP inside forked workers can hang.
        Calibration <- repairXGBoostModels(Calibration)
    }


    if(is.null(Calibration$Definitions)){
        Calibration$Definitions <- data.frame(
        Name=as.vector(as.character(rep("", 75))),
        EnergyMin=as.numeric(rep("", 75)),
        EnergyMax=as.numeric(rep("", 75)),
        stringsAsFactors = FALSE
        )
    }
    
    if(any(names(Calibration$calList) %in% spectralLines)){
        Calibration <- intensity_fix(Calibration)
    }
    
    # Tagged after calPre(), which rebuilds each element's settings and would drop the tag.
    Calibration <- tagSortedStandardsUsed(Calibration)

    # Models fitted on the old split L/M-line windows (which summed the whole spectrum) no longer match the intensities computed now; the app names them on load, and scripts get this message. message(), not warning(), so a session running with warn = 2 still loads.
    split_old <- tryCatch(splitLineRefitElements(Calibration), error=function(e) character(0))
    if(length(split_old) > 0) message("calRDS: these models were fitted on the old split L/M-line intensities and need refitting (review and press Update): ", paste(split_old, collapse=", "))
    xgb_unusable <- tryCatch(xgbUnusableElements(Calibration), error=function(e) character(0))
    if(length(xgb_unusable) > 0) message("calRDS: ", xgbUnusableMessage(xgb_unusable))

    
    

       
    
    
    return(Calibration)
}

#lmSEapprox <- function(calibration, element){
   #predictions <- cloudCalPredict(Calibration=calibration, count.list=list(calibration$), elements.cal=element, variables=names(calibration$Intensities)[!names(calibration$Intensities) %in% "Spectrum"], valdata=calibration$Intensities[,names(calibration$Intensities)[!names(calibration$Intensities) %in% "Spectrum"]], rounding=4, multiplier=1)

#}

#error_estimation <- function(element_model_list){
   #model <- element_model_list$Model
   #cal.type <- element_model_list$CalTable$CalType[1]

    #if(cal.type==1){

    #}

#}
