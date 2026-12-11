

#' Prikking av foretak og avrunding eller prikking av personer
#' 
#' Prikking av foretak og avrunding eller prikking av personer.
#' Sett parameteren `allowTotal` til `TRUE` for at kategorier innen (`within`) foretak skal prikkes samtidig som totalverdier over disse grupperingene tillates publisert.
#' 
#' Default parameterverdier der funksjonen \code{\link{lower_match}} brukes betyr at default er første variabelnavn i `data` 
#' som matcher når det ikke tas hensyn til små eller store bokstaver. Dette betyr, for eksempel, at parameteren `frtk` 
#' ikke må bli spesifisert av brukeren hvis variabelnavnet i inputdata er `"frtk_id_ssb"` eller `"FRTK_ID_SSB"`. 
#' Det kan også være `"frtk_id_SSB"` om man vil.   
#'
#' @param data Datasett som data frame 
#' @param between  Variabler som grupperer foretak for prikking  
#' @param within Ytterligere variabler innen foretak som brukes til avrunding eller prikking av personer
#' @param by Tid eller andre variabler som deler datasettet. Metoden kjøres på hver del og resultatet settes sammen. 
#' @param roundBase Base for avrunding
#' @param maxN Max-verdi for primærprikking av personer.  Ikke-NULL verdi betyr prikking istedenfor avrunding. 
#' @param protectZeros Suppression parameter. Empty cells (count=0) are set as primary suppressed When TRUE.  
#' @param secondaryZeros Suppression parameter.
#' @param freqVar A single variable holding counts (name or number) or NULL in the case of micro data (then variable named `"freq"` will be generated )  
#' @param sector Sektor-variabel som inneholder Privat-koden (se parameter \code{"private"}). 
#' @param private Privat-koden
#' @param nace between-variabel med nace-kode eller koding (starter med) som leter etter slik variabel (`nace` kan settes til `NULL`) 
#' @param nace00 nace-koden som foretrekkes til sekundærprikking  (`nace00` kan settes til `NULL`)
#' @param nace00primary Ved FALSE utelates nace00-koden (se over) fra primærprikking  
#' @param frtk foretak variabel 
#' @param virk virksomhet variabel
#' @param unik unik variabel  
#' @param makeunik Unik variabel genereres ved TRUE ellers antas det at den finnes
#' @param removeZeros When TRUE, rows with zero count will be removed from the data within the algorithm. 
#'                    Default er at parameteren er motsatt av `protectZeros`. 
#'                    Altså 0-er i data fjernes når 0-er ikke skal prikkes. 
#'                    Parameteren har betydning for telling av antall foretak bak et tall. 
#' @param preAggregate Input til \code{\link{GaussSuppressionFromData}}. Parameteren er med her for testing og sammenlikning av resultater. 
#' @param output Ved avrunding kan ulike type output velges. Enten "rounded" (samme som NULL) eller "suppressed" (liste med begge hvis noe annet). 
#'               Her kan det bli endring. 
#' @param decimal **Ved TRUE** returneres indre celle-data med desimaltall. Dette kan fungere som input seinere (se nedenfor).  
#'                Når, i tillegg, `maxN` er `NULL` (default), er det mulig å spesifisere `between` som en formel (se eksempel).
#'   
#' **Ved `decimal` som en data-frame** antas at dette er indre celle-data med desimaltall. Prikking vil baseres på aggregering av disse.                                  
#' 
#' @param freqDec Navn på variabel(er) med desimaltall eller koding (starter med). Brukes når `decimal` er en data-frame. 
#' @param nRep Antall desimaltallsvariabler, \code{\link{GaussSuppressDec}} parameter.
#' @param digitsA  \code{\link{GaussSuppressDec}} parameter (9 er vanligvis ok)
#' @param digitsB  \code{\link{SuppressionFromDecimals}} parameter (5 er ok når nRep=3)
#' @param allowTotal Når TRUE, ingen prikking når alle within-variabler er `"Total"`. 
#' @param til0 Når TRUE: Når ikke-prikket tall som følge av `allowTotal=TRUE` er avrundet til 0 blir
#'             prikking av undergrupper av denne opphevet og erstattet med 0.  
#' @param iWait Minimum antall sekunder mellom hver gang det skrives ut ekstra informasjon fra prikkerutinen.    
#' @param k1 Parameter for dominansregel. Primærprikking når ett privat foretak har mer enn k1% av antall personer i den aktuelle tabellcellen.
#' @param k2 Parameter for dominansregel. Primærprikking når to private foretak har mer enn k2% av antall personer i den aktuelle tabellcellen.
#' @param pPercent Parameter for p%-regel som er alternativ til dominansregel. Dersom denne spesifiseres, ignoreres k1 og k2. 
#' @param use_freqVar \code{\link[GaussSuppression]{GaussSuppressDec}} parameter.  TRUE betyr at desimaltallene er syntetiske frekvenstall.
#'                    Ved FALSE (default) varierer desimaltallene  rundt 0. 
#' @param decimal_warning  Når TRUE: Det sjekkes om aggregerte frekvenser fra desimaldata-input samsvarer med frekvenser beregnet fra data-input   
#'                 (variabelen "original" i output fra \code{\link{PLSroundingSuppressed}}. Ved avvik kommer warning og det skrives ut noen rader.
#'                 Begge datasettene kan sees ved å endre parameteren `output` (se over).
#' @param double_vars Spesifisering av doble nace-koder, f.eks: 
#'                           `list(nar8_begge = c("nar8", "nar8_ny"), nar17_begge = c("nar17", "nar17_ny"))`.
#'                    Da brukes `nar8_begge` og `nar17_begge` i `between`-formel, 
#'                    mens de andre kodene er variablene i `data` for gammel og ny standard. 
#' @param double_priority Spesifisering av prioritet tilknyttet doble nace-koder, samt spesifisering av spesielle kjøringer. 
#'                        Mulige valg er 
#' * **`0`:** Kun differanseceller nedprioriteres.
#' * **`1` eller `2`:** Første eller andre nace-kode prioriteres.
#' * **`-1` eller `-2`:** Kjøring med kun første eller andre nace-kode.
#' * **`-9`:**  Kjøring ute bruk av prioritering (for testing). 
#' @param use_diff_groups Hvorvidt differanseceller skal hensyntas. Mulige valg er 
#'                        `FALSE` (nei), 
#'                        `TRUE` (kun enkle differanser) eller 
#'                        `"extra"` (kompliserte differanseceller inkluderes).  
#'
#' @param linkedGauss Hvorvidt en linked-table-algoritme skal benyttes.
#'                    Parameteren har betydning når `decimal = TRUE` og `double_vars` benyttes.
#'                    Ved annen input enn `TRUE` eller `FALSE` (default), 
#'                    benyttes parameteren direkte som input til 
#'                    [GaussSuppression::GaussSuppressDec()]. 
#'                    Merk at `TRUE` er det samme som  `"super-consistent"`.
#'                    Se mer beskrivelse med eksempler på egen side: [SdcForetakPerson_extra_details]. 
#' 
#' @param linked_table Spesifisering tilknyttet doble nace-koder når når decimal er en data-frame.
#'                     Når parameteren benyttes ignoreres  `freqDec`-parameteren.                       
#' * **`0`:** Default. Ingen  spesifisering.
#' * **`1`:** Desimaltall for første nace-kode benyttes.
#' * **`2`:** Desimaltall for andre nace-kode benyttes.
#' 
#' @param collapseAware Parameter til [GaussSuppression::GaussSuppressionFromData()] 
#'        tilknyttet bruken av `linkedGauss`. Det gir liten mening med annet enn 
#'        `collapseAware = TRUE` (default). 
#'        Ellers vil ikke differanseceller være beskyttet.  
#'        Parameteren er med slik at effekten av denne kan undersøkes. 
#' @param decimal_1 Tidligere desimaltall-output relatert til den første nace-koden, i hendhold til spesifiseringen av `double_vars`.
#'        Ny output vil bestå av nye desimaltall for begge-nacekodene, men det er tatt hensyn til `decimal_1` på en slik måte 
#'        at prikkingen forblir uendret.  
#'        Når `decimal_1` er input skal det være unødvendig å spesifisere `double_priority`.
#'         Se eksempler på [SdcForetakPerson_extra_details]
#' @param decimal_2 Tidligere desimaltall-output relatert til den andre nace-koden. 
#' 
#' @return data frame 
#' @export
#' @importFrom GaussSuppression GaussSuppressionFromData NcontributorsHolding Ncontributors GaussSuppressDec SuppressionFromDecimals MaxContribution
#' @importFrom SSBtools WildcardGlobbingVector SortRows RowGroups Match CheckInput
#' @importFrom methods hasArg
#' @importFrom stats aggregate delete.response formula terms setNames
#' @importFrom utils flush.console head
#' @importFrom rlang warn
#' @examples
#' 
#' prikkeVarA <- c("arb_fylke", "ARB_ARBKOMM", "nar8", "sektor")
#' prikkeVarB <- c("arb_fylke", "ARB_ARBKOMM", "nar17")
#' 
#' z <- SdcData("syssel27")
#' 
#' SdcForetakPerson(z, between = prikkeVarA)
#' SdcForetakPerson(z, between = prikkeVarA, output = "suppressed")
#' 
#' SdcForetakPerson(z, between = prikkeVarB, within = "PERS_KJOENN")
#' 
#' SdcForetakPerson(z, between = prikkeVarA, maxN = 2)
#' SdcForetakPerson(z, between = prikkeVarA, maxN = 2, decimal = TRUE)
#' SdcForetakPerson(z, between = prikkeVarB, within = "PERS_KJOENN", maxN = 2, decimal = TRUE)
#' 
#' z100 <- SdcData("syssel100")
#' out <- SdcForetakPerson(z100, between = prikkeVarB, within = c("PERS_KJOENN", "alder6"))
#' head(out)
#' tail(out)
#' 
#' # Bruke av dominansregler
#' outD <- SdcForetakPerson(z100, between = prikkeVarB, within = c("PERS_KJOENN", "alder6"), 
#'                          k1 = 40, k2 = 50, output = "suppressed")
#' outD                        
#' 
#' # Setter  allowTotal = TRUE
#' outT <- SdcForetakPerson(z100, between = prikkeVarB, within = c("PERS_KJOENN", "alder6"), 
#'                          allowTotal = TRUE)
#' # Rader som har gitt ulik prikking
#' rader <- which(is.na(outT$roundedSuppressed) != is.na(out$roundedSuppressed))
#' out[rader, ]
#' outT[rader, ]
#' 
#' # Ser effekt av allowTotal ved bare prikking
#' outP <- SdcForetakPerson(z100, between = prikkeVarB, within = c("PERS_KJOENN", "alder6"), maxN = 1)
#' outTP <- SdcForetakPerson(z100, between = prikkeVarB, within = c("PERS_KJOENN", "alder6"), maxN = 1, 
#'                           allowTotal = TRUE)
#' # Rader som har gitt ulik primærprikking 
#' raderP <- which(outTP$primary != outP$primary)
#' outP[raderP, ]   # Her ble allikevel prikking til slutt lik (suppressed)
#' outTP[raderP, ]  # Dette pga. singleton-håndtering (1-ere som kan avsløres)
#' 
#' 
#' # Finner data desimaltall med mange variabler som tas hensyn til.  
#' # Dessverre en warning som kan sees bort fra 
#' # Kan unngaas med dataDec <- suppressWarnings(SdcForetakPerson(.....
#' prikkeVarC <- c("arb_fylke", "ARB_ARBKOMM", "nar8", "sektor", "nar17")
#' dataDec <- SdcForetakPerson(z100, between = prikkeVarC, nace = "nar8", decimal = TRUE)
#' 
#' # Bruker desimaltall som utgangspunkt for prikking
#' outA <- SdcForetakPerson(z100, between = prikkeVarA, decimal = dataDec)
#' outB <- SdcForetakPerson(z100, between = prikkeVarB, within = "PERS_KJOENN", decimal = dataDec)
#' 
#' # Desimaltall kan genereres med formel 
#' dataDec2 <- SdcForetakPerson(z100, between = 
#'                  ~(arb_fylke + ARB_ARBKOMM) * nar8 * sektor + (arb_fylke + ARB_ARBKOMM) * nar17, 
#'                  nace = "nar8", decimal = TRUE)
#' 
#' # Lager data med to stataar
#' z100$stataar <- "2019"
#' z$stataar <- "2020"
#' z127 <- rbind(z100, z)
#' out127 <- SdcForetakPerson(z127, between = prikkeVarB, by = "stataar")
#' head(out127)
#' tail(out127)
#' 
#' 
#' ###############################################################
#' #  Bruk av double_vars, use_diff_groups og double_priority
#' ###############################################################
#' 
#' # Genererer først noen doble nace-koder i dataene
#' z100$nar8_ny <- z100$nar8
#' z100$nar17_ny <- z100$nar17
#' z100$nar8_ny[31:32] <- "X"
#' z100$nar17_ny[31:32] <- "X"
#' z100$nar8_ny[40:41] <- "Y"
#' z100$nar17_ny[40:41] <- "Y"
#' 
#' 
#' #  "nar8_ny" og "nar17_ny" prioriteres
#' dataDec2c <- SdcForetakPerson(z100, 
#'     between = ~(arb_fylke + ARB_ARBKOMM) * nar8_begge * sektor + 
#'                (arb_fylke + ARB_ARBKOMM) * nar17_begge, 
#'     nace = "nar8", decimal = TRUE, 
#'     double_vars = list(nar8_begge = c("nar8", "nar8_ny"), 
#'                        nar17_begge = c("nar17", "nar17_ny")), 
#'     use_diff_groups = TRUE, 
#'     double_priority = 2)
#' outA <- SdcForetakPerson(z100, between = prikkeVarA, decimal = dataDec2c)
#' outB <- SdcForetakPerson(z100, between = prikkeVarB, within = "PERS_KJOENN", decimal = dataDec2c)
#' sum(is.na(outA$roundedSuppressed)) + sum(is.na(outB$roundedSuppressed))  # antall prikker
#' 
#' 
#' #  "nar8" og "nar17" prioriteres
#' dataDec2c <- SdcForetakPerson(z100, 
#'     between = ~(arb_fylke + ARB_ARBKOMM) * nar8_begge * sektor + 
#'                (arb_fylke + ARB_ARBKOMM) * nar17_begge, 
#'     nace = "nar8", decimal = TRUE, 
#'     double_vars = list(nar8_begge = c("nar8", "nar8_ny"), 
#'                        nar17_begge = c("nar17", "nar17_ny")), 
#'     use_diff_groups = TRUE, 
#'     double_priority = 1)
#' outA <- SdcForetakPerson(z100, between = prikkeVarA, decimal = dataDec2c)
#' outB <- SdcForetakPerson(z100, between = prikkeVarB, within = "PERS_KJOENN", decimal = dataDec2c)
#' sum(is.na(outA$roundedSuppressed)) + sum(is.na(outB$roundedSuppressed))  # antall prikker
#' 
#' 
#' ###########################################################
#' # Se flere eksempler på ?SdcForetakPerson_extra_details 
#' ###########################################################
#' 
SdcForetakPerson = function(data, between  = NULL, within = NULL, by = NULL, 
                            roundBase = 3, maxN = NULL,
                            protectZeros = FALSE, 
                            secondaryZeros = FALSE,
                            freqVar = NULL,
                            sector = lower_match(data, "sektor"),
                            private = "Privat",
                            nace = c("nar*", "NACE*", "nace*"), nace00="00",
                            nace00primary = FALSE,
                            frtk = lower_match(data, "frtk_id_ssb"), 
                            virk = lower_match(data, "virk_id_ssb"), 
                            unik = lower_match(data, "unik_id"), 
                            makeunik = TRUE, removeZeros = !protectZeros, preAggregate = TRUE,
                            output = NULL,
                            decimal = FALSE, 
                            freqDec = "freqDec*",
                            nRep = 3,
                            digitsA = 9,
                            digitsB = 5,
                            allowTotal = FALSE,
                            til0 = TRUE,
                            iWait = Inf, 
                            k1 = NULL,
                            k2 = 2*k1,
                            pPercent = NULL,
                            use_freqVar = FALSE, 
                            decimal_warning = TRUE,
                            double_vars = NULL,
                            double_priority = 0,
                            use_diff_groups = FALSE,
                            linkedGauss = FALSE,
                            linked_table = 0,
                            collapseAware = TRUE,
                            decimal_1 = NULL,
                            decimal_2 = NULL){
  
  argOutput <- get0("GaussSuppressionFromData_argOutput", ifnotfound = "publish") # special input for testing from global environment
  
  if (is.data.frame(decimal)){
    dataDec <- decimal
    decimal <- FALSE
    nace <- NULL
  } else {
    dataDec <- NULL
    decimal_warning <- FALSE
  }
  
  if(is.null(double_vars)) {
    if(!is.null(decimal_1) | !is.null(decimal_2)) {
      warning("decimal_1 og decimal_2 ignoreres når double_vars ikke er spesifisert")
    } 
  } else {
    if(!is.null(decimal_1) & !is.null(decimal_2)) {
      stop("Både decimal_1 og decimal_2 kan ikke spesifiseres samtidig")
    }
  }
  
  input_d <- 0
  
  if (is.null(output)) 
    output = "rounded"
  
  if (hasArg("freqvar"))
    stop('Misspelled parameter "freqvar" found. Use "freqVar".')
  if (hasArg("roundbase"))
    stop('Misspelled parameter "roundbase" found. Use "roundBase".')
  if (hasArg("maxn"))
    stop('Misspelled parameter "maxn" found. Use "maxN".')
  
  #if(!is.null(maxN))
  #  stop("Bruk av maxN er ikke implementert")
  
  #if(sector != "sektor")
  #  stop("Bruk av sector er ikke implementert")
  
  if (length(class(data)) > 1 | class(data)[1] != "data.frame") 
    data <- as.data.frame(data)
  
  
  CheckInput(by,  type = "varNrName", data = data, okNULL = TRUE, okSeveral = TRUE)
  CheckInput(double_priority, type = "integer", alt = c(-9, -2:2))
  CheckInput(linked_table, type = "integer", alt = 0:2)
  
  if (isTRUE(linkedGauss)) {
    linkedGauss <- "super-consistent"
  }
  if (isFALSE(linkedGauss)) {
    linkedGauss <- NULL
  }
  
  if (linked_table > 0) {
    freqDec <- paste0(c("a_", "b_")[linked_table], "freqDec*")
  }
  
  if(!is.null(by)){
    if(!is.null(double_vars)){
     stop("double_vars kombinert med by er ikke implementert")
    }
    
    if(!(output %in% c("rounded", "suppressed")))
      stop('Output must be "rounded" or "suppressed" when non-NULL "by"')
    return(KostraApply( data=data, by=by, Fun=SdcForetakPerson, dataDec = dataDec, 
                        between  = between , within = within, roundBase = roundBase, maxN = maxN, 
                        protectZeros = protectZeros, secondaryZeros = secondaryZeros, freqVar = freqVar,  
                        sector=sector, private = private,
                        nace = nace, nace00=nace00, nace00primary = nace00primary, 
                        frtk=frtk, virk=virk, unik =unik, makeunik =makeunik, 
                        removeZeros = removeZeros, preAggregate = preAggregate, output = output, 
                        decimal = decimal, freqDec = freqDec, 
                        nRep = nRep, digitsA = digitsA, digitsB = digitsB,
                        allowTotal = allowTotal, til0 = til0, iWait = iWait,
                        k1 = k1, k2 = k2, pPercent =  pPercent,
                        use_freqVar = use_freqVar,
                        decimal_warning = decimal_warning)) 
  }
  
  
  ignore_vars <- list()
  if(class(between)[1] == "formula"){
    if(!decimal | !is.null(maxN)){
      stop("between som formel bare implementert for decimal=TRUE/maxN=NULL")
    }
    formula_decimal <- between
    if (!is.null(double_vars)) {
      if (!is.null(decimal_1)) {
        input_decimal <- decimal_1
        input_d <- 1
      } else if (!is.null(decimal_2)) {
        input_decimal <- decimal_2
        input_d <- 2
      } 
      if (input_d) {
        input_d_double_vars <- double_vars
        for (i in seq_along(double_vars)) {
          input_d_double_vars[[i]] <- input_d_double_vars[[i]][input_d]
        }  
        input_d_formula <- SSBtools::substitute_formula_vars(formula_decimal, input_d_double_vars)
      }
      
      
      if (double_priority %in% c(-1, -2)) {
        for (i in seq_along(double_vars)) {
          double_vars[[i]] <- double_vars[[i]][-double_priority]
        }
      } else {
        ignore_vars <- list(ignore_vars = character(0), ignore_diff = character(0))
        for (i in seq_along(double_vars)) {
          if (double_priority >= 1) {
            ignore_vars[["ignore_vars"]] <- 
              c(ignore_vars[["ignore_vars"]], rev(double_vars[[i]])[double_priority])
          }
        }
        if (!isFALSE(use_diff_groups)) {
          for (i in seq_along(double_vars)) {
            names_data <- names(data)
            data <- my_data_diff_groups(data, 
                                        input_vars = double_vars[[i]], 
                                        diff_extra = identical(use_diff_groups, "extra"), 
                                        diff_name = names(double_vars)[i])
            if (double_priority >= 0) {
              ignore_vars[["ignore_diff"]] <- c(ignore_vars[["ignore_diff"]], comment(data))
            }
            double_vars[[i]] <- c(double_vars[[i]], comment(data))
          }
          comment(data) <- NULL
        }
      }
      if (!is.null(linkedGauss) & double_priority >= 0) {
        double_vars_a <- double_vars
        double_vars_b <- double_vars
        for (i in seq_along(double_vars)) {
          double_vars_a[[i]] <- double_vars[[i]][-2]
          double_vars_b[[i]] <- double_vars[[i]][-1]
        }
        formula_decimal <- list(
          a = SSBtools::substitute_formula_vars(formula_decimal, double_vars_a),
          b = SSBtools::substitute_formula_vars(formula_decimal, double_vars_b))
      } else {
        formula_decimal <- SSBtools::substitute_formula_vars(formula_decimal, double_vars) 
      }
    }
    dimVar_decimal <- NULL
    if (is.list(formula_decimal)) {
      formula_ <-  SSBtools::combine_formulas(formula_decimal)
    } else {
      formula_ <- formula_decimal
    }
    between <- row.names(attr(delete.response(terms(formula_)), "factors"))
  } else {
    formula_decimal <- NULL
    dimVar_decimal <- between
  }
  
  CheckInput(between, type = "varNrName", data = data, okNULL = TRUE, okSeveral = TRUE)
  CheckInput(within,  type = "varNrName", data = data, okNULL = TRUE, okSeveral = TRUE)
  CheckInput(roundBase,   type = "integer", min = 2, okNULL = TRUE)
  CheckInput(maxN,   type = "integer", okNULL = TRUE)
  CheckInput(freqVar,  type = "varNrName", data = data, okNULL = TRUE)
  
  if(!is.null(between)) between <- names(data[1, between, drop = FALSE])
  if(!is.null(within))  within  <- names(data[1, within, drop = FALSE])
  if(!is.null(freqVar)) freqVar <- names(data[1, freqVar, drop = FALSE])
  
  if (removeZeros & !is.null(freqVar)) 
    data <- data[data[[freqVar]] != 0, , drop = FALSE]
  
  # nace brukes bare sammen med nace00
  if (length(nace00) == 0) nace <- NULL
  
  
  if(is.null(freqVar)){
    # freqVar <- "sySseLsaTte" # Kun variabelnavn som brukes internt
    # data$sySseLsaTte <- 1L
    if ("freq" %in% names(data)) {
      warning("'freq' is set to 1's. 'freq' existing in data is not used")
    }
    freqVar <- "freq"
    data$freq <- 1L
  }
  
  
  alleVar <- c(between , within)
  
  supData <- NULL
  prikkData <- NULL
  
  if(length(between )>0){
    
    if(is.null(dataDec)){
      
      CheckInput(sector,  type = "varNrName", data = data, okNULL = TRUE)
      CheckInput(frtk,  type = "varNrName", data = data, okNULL = TRUE)
      CheckInput(virk,  type = "varNrName", data = data, okNULL = TRUE)
      if(!makeunik) CheckInput(unik,  type = "varNrName", data = data, okNULL = TRUE)
      
      
      data <- Make_FRTK_VIRK_UNIK_AggVar(data, frtk=frtk, virk=virk, unik =unik, varnames = c("FRTK_VIRK_UNIK", NA, NA, NA, NA, NA, NA))
      
      if (!is.null(nace)) {
        if(length(nace)){
          nace <- WildcardGlobbingVector(names(data[1, between, drop=FALSE]), nace)
          if(length(nace)==0){
            warning("Ingen nace-variabel funnet")
          }
          if(length(nace)>1){
            stop("nace-variabel ikke unikt spesifisert")
          }
        }
      }
      
      if(length(nace)==0){
        nace = NULL
      }
      
      Primary_FRTK_VIRK_UNIK_sektor_here <- Primary_FRTK_VIRK_UNIK_sektor_dominance 
      
    }
    
    if(is.null(dataDec)){
      if (!is.null(nace)) {
        data$narWeight <- Make_NarWeight_00(data, nace, nace00)
        if(!nace00primary){
          Primary_FRTK_VIRK_UNIK_sektor_here <- c(Primary_FRTK_VIRK_UNIK_sektor_dominance, Primary_NA_when_weight_is_0)
        }
      } else {
        data$narWeight <- 1L
      }
    }
    
    if(is.null(maxN)){
      if(is.null(dataDec)){
        if(decimal){
          
          if(argOutput != "publish"){
            prikkData   <-    GaussSuppressionFromData(data, dimVar = dimVar_decimal, freqVar = freqVar, 
                                          formula = formula_decimal,
                                          charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                          weightVar = "narWeight", protectZeros = protectZeros, maxN = -1, 
                                          secondaryZeros = secondaryZeros,
                                          primary = Primary_FRTK_VIRK_UNIK_sektor_here, 
                                          singleton = NULL, singletonMethod = "none", preAggregate = preAggregate,
                                          sector = sector, private = private, #output = "publish_inner",
                                          output = argOutput, 
                                          iWait = iWait, 
                                          k1 = k1, k2 = k2, pPercent =  pPercent, 
                                          candidates = candidates_ignore_vars,
                                          ignore_vars = ignore_vars,
                                          avoidHierarchical = TRUE, hierarchical_extend0 = TRUE,
                                          linkedGauss = linkedGauss, collapseAware = collapseAware)
            return(prikkData)
          }
          
          
          if (input_d) {
            
            suppressed_from_input_d <- SuppressionFromDecimals(input_decimal,
                                               freqVar = freqVar,
                                               formula = input_d_formula,
                                               avoidHierarchical = TRUE, hierarchical_extend0 = TRUE,
                                               decVar = WildcardGlobbingVector(names(input_decimal), freqDec),
                                               preAggregate = preAggregate, digits = digitsB)
            
             a <-         special_additional_suppression_special(data,
                                          suppressedData = suppressed_from_input_d,
                                          dimVar = dimVar_decimal, freqVar = freqVar, 
                                          formula = formula_decimal,
                                          charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                          weightVar = "narWeight", protectZeros = protectZeros, maxN = -1, 
                                          secondaryZeros = secondaryZeros,
                                          primary = Primary_FRTK_VIRK_UNIK_sektor_here, 
                                          singleton = NULL, singletonMethod = "none", preAggregate = preAggregate,
                                          sector = sector, private = private, 
                                          output = "publish_inner", # output = ifelse(is.null(formula_decimal), "publish_inner", "inner"),
                                          nRep = nRep, digits = digitsA,  mismatchWarning = digitsB, 
                                          iWait = iWait,
                                          k1 = k1, k2 = k2, pPercent =  pPercent, 
                                          use_freqVar = use_freqVar, 
                                          candidates = candidates_ignore_vars,
                                          ignore_vars = ignore_vars,
                                          avoidHierarchical = TRUE, hierarchical_extend0 = TRUE,
                                          linkedGauss = linkedGauss, collapseAware = collapseAware, linked_rep = TRUE)
           
          } else {
            a <-         GaussSuppressDec(data, dimVar = dimVar_decimal, freqVar = freqVar, 
                                          formula = formula_decimal,
                                          charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                          weightVar = "narWeight", protectZeros = protectZeros, maxN = -1, 
                                          secondaryZeros = secondaryZeros,
                                          primary = Primary_FRTK_VIRK_UNIK_sektor_here, 
                                          singleton = NULL, singletonMethod = "none", preAggregate = preAggregate,
                                          sector = sector, private = private, 
                                          output = "publish_inner", # output = ifelse(is.null(formula_decimal), "publish_inner", "inner"),
                                          nRep = nRep, digits = digitsA,  mismatchWarning = digitsB, 
                                          iWait = iWait,
                                          k1 = k1, k2 = k2, pPercent =  pPercent, 
                                          use_freqVar = use_freqVar, 
                                          candidates = candidates_ignore_vars,
                                          ignore_vars = ignore_vars,
                                          avoidHierarchical = TRUE, hierarchical_extend0 = TRUE,
                                          linkedGauss = linkedGauss, collapseAware = collapseAware, linked_rep = TRUE)
          }
          
          if(!is.null(formula_decimal)){
            b <- a$publish
            a <- a$inner
            if(any(b$unsafe)){
              b <- cbind(term_labels = SSBtools::output_term_labels(b), b)
              b <- b[b$unsafe, , drop = FALSE]
              b <- b[order(b$freq, decreasing = TRUE), , drop = FALSE]
              is_diff <- grepl("diff_(1_2|2_1)", b$term_labels)
              is_diff_extra <- grepl("diff_(1_2|2_1)_[0-9]{3}(:|$)", b$term_labels)
              is_no_diff <- !is_diff 
              is_diff_simple <- is_diff & !is_diff_extra
              
              s0 <- paste(nrow(b), "unsafe primary cells in GaussSuppressionFromData output")
              
              try({
                b$term_labels <- vapply(seq_len(nrow(b)), function(i) {
                  vars <- strsplit(b$term_labels[i], ":", fixed = TRUE)[[1]]
                  paste(paste0(vars, "-", b[i, vars]), collapse = ":")
                }, character(1))
              }, silent = TRUE)
              
              rlang::warn(c(
                i = s0,
                group_message(b, is_no_diff, "vanlige", "x", 10),
                group_message(b, is_diff_simple, "enkel diff", "!", 5),
                group_message(b, is_diff_extra, "diff_ekstra", "*", 3)
              ))
            }
            # names(a)[names(a) == freqVar] <- "freq"
            return(a[names(a) != "narWeight"])
          }
          
          dimVarOut <- between[between %in% names(a$publish)]
          ma <- Match(a$publish[dimVarOut], a$inner[dimVarOut])
          prikkData <- cbind(a$inner[ma[!is.na(ma)], between, drop = FALSE], 
                             a$publish[!is.na(ma), !(names(a$publish) %in% c(between, "narWeight", "primary")), drop = FALSE])
          names(prikkData)[names(prikkData) == "suppressed"] <- "prikk"
          prikkData$prikk <- as.integer(prikkData$prikk)
          rownames(prikkData) <- NULL
          return(prikkData)
        } else {
          prikkData <- GaussSuppressionFromData(data, dimVar = between , freqVar = freqVar, 
                                                charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                                weightVar = "narWeight", protectZeros = protectZeros, maxN = -1, 
                                                secondaryZeros = secondaryZeros,
                                                primary = Primary_FRTK_VIRK_UNIK_sektor_here, 
                                                singleton = NULL, singletonMethod = "none", preAggregate = preAggregate,
                                                sector = sector, private = private, 
                                                output = argOutput, 
                                                iWait = iWait,
                                                k1 = k1, k2 = k2, pPercent =  pPercent)
          if(argOutput != "publish"){
            return(prikkData)
          }
        }
        
        if(output == "suppressed"){
          prikkData$prikk <- as.integer(prikkData$suppressed)
          return(prikkData)
        }
        
        # Lager prikkede kombinasjoner
        supData <- GaussSuppressed(prikkData, between )
      } else {
        notInDataDec <- between[!(between %in% names(dataDec))]
        if(length(notInDataDec)){
          stop(paste("Mangler i decimal: ",paste(notInDataDec, collapse = ", ")))
        }
        
        if(length(freqVar)){
          uniqueBetween <-  RowGroups(data[data[[freqVar]]>0, between, drop=FALSE], TRUE)$groups 
        } else {
          uniqueBetween <-  RowGroups(data[between], TRUE)$groups 
        }
        ma<- Match(uniqueBetween, dataDec[between])
        if(anyNA(ma)){
          print(uniqueBetween[head(which(is.na(ma))), ,drop=FALSE])
          stop("Finner ikke matchende rader i decimal")
        }
        freqDecNames <- WildcardGlobbingVector(names(dataDec), freqDec)
        if(!length(freqDecNames)){
          stop("Ingen freqDec-variabelnavn funnet")
        }
        prikkData <- SuppressionFromDecimals(dataDec, dimVar = between , freqVar = freqVar, #freqVar = "freq", 
                                              decVar = freqDecNames, preAggregate = preAggregate, digits = digitsB)
        if(output == "suppressed"){
          prikkData$prikk <- as.integer(prikkData$suppressed)
          return(prikkData)
        }
        
        # Lager prikkede kombinasjoner
        supData <- GaussSuppressed(prikkData, between )
      }
    }  
  } # if(length(between )>0){
  
  if(output == "suppressed") return(prikkData)
  
  
  if(!is.null(maxN)){
    
    # Når nace00primary = FALSE kan noen enere være ikke-primærprikket
    singletonMethod = ifelse(secondaryZeros | !nace00primary, "anySumNOTprimary", "anySum")
    
    if(decimal){
      if(length(between )>0){
        a <- GaussSuppressDec(data, dimVar = alleVar, freqVar = freqVar, 
                                              charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                              weightVar = "narWeight", protectZeros = protectZeros, maxN = maxN,
                                              secondaryZeros = secondaryZeros,
                                              primary = Primary_FRTK_VIRK_UNIK_sektor_here, # singleton = NULL, singletonMethod = "none", 
                                              preAggregate = preAggregate,
                                              sector = sector, private = private, between = between,
                                              nRep = nRep, digits = digitsA,  mismatchWarning = digitsB, 
                                              singletonMethod = singletonMethod, output = "publish_inner",
                                              allowTotal = allowTotal, 
                                              iWait = iWait,
                                              k1 = k1, k2 = k2, pPercent =  pPercent,
                                              use_freqVar = use_freqVar)
      } else {
        a <- GaussSuppressDec(data, dimVar = alleVar, freqVar = freqVar, 
                                              protectZeros = protectZeros, maxN = maxN, 
                                              secondaryZeros = secondaryZeros,
                                              preAggregate = preAggregate,
                                              nRep = nRep, digits = digitsA,  mismatchWarning = digitsB,
                                              singletonMethod = singletonMethod, output = "publish_inner", 
                                              iWait = iWait, 
                                              use_freqVar = use_freqVar)
      }
      
      between <- alleVar # endrer siden delvis gjenbruk av kode 
      
      dimVarOut <- between[between %in% names(a$publish)]
      ma <- Match(a$publish[dimVarOut], a$inner[dimVarOut])
      prikkData <- cbind(a$inner[ma[!is.na(ma)], between, drop = FALSE], 
                         a$publish[!is.na(ma), !(names(a$publish) %in% c(between, "narWeight", "primary")), drop = FALSE])
      names(prikkData)[names(prikkData) == "suppressed"] <- "prikk"
      prikkData$prikk <- as.integer(prikkData$prikk)
      rownames(prikkData) <- NULL
      return(prikkData)
      

    }  
    if(is.null(dataDec)){
      if(length(between )>0){
        prikkData <- GaussSuppressionFromData(data, dimVar = alleVar, freqVar = freqVar, 
                                              charVar = c(sector, "FRTK_VIRK_UNIK"), 
                                              weightVar = "narWeight", protectZeros = protectZeros, maxN = maxN,
                                              secondaryZeros = secondaryZeros,
                                              primary = Primary_FRTK_VIRK_UNIK_sektor_here, # singleton = NULL, singletonMethod = "none", 
                                              preAggregate = preAggregate,
                                              sector = sector, private = private, between = between,
                                              singletonMethod = singletonMethod,
                                              allowTotal = allowTotal, 
                                              iWait = iWait,
                                              k1 = k1, k2 = k2, pPercent =  pPercent)
      } else {
        prikkData <- GaussSuppressionFromData(data, dimVar = alleVar, freqVar = freqVar, 
                                              protectZeros = protectZeros, maxN = maxN, 
                                              secondaryZeros = secondaryZeros,
                                              preAggregate = preAggregate,
                                              singletonMethod = singletonMethod,
                                              iWait = iWait)
      }
    } else {
      
      between <- alleVar # endrer siden delvis gjenbruk av kode 
      
      notInDataDec <- between[!(between %in% names(dataDec))]
      if(length(notInDataDec)){
        stop(paste("Mangler i decimal: ",paste(notInDataDec, collapse = ", ")))
      }
      
      if(length(freqVar)){
        uniqueBetween <-  RowGroups(data[data[[freqVar]]>0, between, drop=FALSE], TRUE)$groups 
      } else {
        uniqueBetween <-  RowGroups(data[between], TRUE)$groups 
      }
      ma<- Match(uniqueBetween, dataDec[between])
      if(anyNA(ma)){
        print(uniqueBetween[head(which(is.na(ma))), ,drop=FALSE])
        stop("Finner ikke matchende rader i decimal")
      }
      freqDecNames <- WildcardGlobbingVector(names(dataDec), freqDec)
      if(!length(freqDecNames)){
        stop("Ingen freqDec-variabelnavn funnet")
      }
      prikkData <- SuppressionFromDecimals(dataDec, dimVar = between, freqVar = freqVar, # freqVar = "freq", 
                                           decVar = freqDecNames, preAggregate = preAggregate, digits = digitsB)
      prikkData <- prikkData[!(names(prikkData) %in% c(freqDecNames, "primary"))] 
      
    }

    ############################################
    # Endring foreløpig output til å være lik tidligere ArbForhold/Lonnstaker 
    ############################################
    # Endrer fra TRUE/FALSE til 0/1
    
    if(!is.null(prikkData$primary))
      prikkData$primary <- as.integer(prikkData$primary)
    prikkData$suppressed <- as.integer(prikkData$suppressed)
    # Tar bort weight og inn med prikket på samme plass
    names(prikkData)[names(prikkData) == "narWeight"] <- "prikket"
    prikkData$prikket <- prikkData[[freqVar]]  # prikkData$freq
    prikkData$prikket[prikkData$suppressed==1] <- NA
    
    
    rownames(prikkData) <- NULL
    
    return(prikkData)
  }
  
  cat("[aggregate for PLSroundingSuppressed ", dim(data)[1], "*", dim(data)[2], "->", sep = "")
  flush.console()
  
  aggData <- aggregate(data[, freqVar, drop = FALSE], data[, alleVar], sum)
  
  cat(dim(aggData)[1], "*", dim(aggData)[2], "]\n", sep = "")
  flush.console()
  
  
  prsData <- PLSroundingSuppressed(aggData, freqVar, dataSuppressed = supData, roundBase = roundBase, allowTotal = allowTotal)
  
  prsData <- prsData[, !(names(prsData) %in% "nCells")]
  
  if (allowTotal & til0) {
    if (!is.null(supData)) {
      ma <- which(!is.na(Match(prsData[, names(supData), drop = FALSE], supData)))
      ma1 <- ma[!is.na(prsData$roundedSuppressed[ma])]
      ma1 <- ma1[prsData$roundedSuppressed[ma1] == 0L]
      ma2 <- !is.na(Match(prsData[ma, names(supData), drop = FALSE], prsData[ma1, names(supData), drop = FALSE]))
      prsData$roundedSuppressed[ma[ma2]] <- 0L
    }
  }
  
  if (decimal_warning) {
    if (length(within)) {
      within_ <- within[within %in% names(prsData)]
      total_rows <- rowSums(prsData[within_] == "Total") == length(within_)
    } else {
      total_rows <- rep(TRUE, nrow(prsData))
    }
    ma <- Match(prsData[total_rows, names(supData), drop = FALSE], prikkData[names(supData)])
    
    ind1 <- which(total_rows)[!is.na(ma)]
    ind2 <- ma[!is.na(ma)]
    f1 <- prsData[["original"]][ind1]
    f2 <- prikkData[[freqVar]][ind2]
    ind_diff <- which(abs(f2 - f1) >= 1)
    if (length(ind_diff)) {
      warning(paste("Frekvensavvik i", length(ind_diff), "rader."))
      message(paste(length(head(ind_diff)), "av", length(ind_diff), "rader med frekvensavvik:"))
      print(prsData[ind1[head(ind_diff)], , drop = FALSE])
      print(prikkData[ind2[head(ind_diff)], , drop = FALSE])
    }
  }
  
  if(output == "rounded")
    return(prsData)
  
  list( rounded = prsData, suppressed = prikkData)
}
  


my_data_diff_groups <- function(data, diff_name, ...) {
  ncol_data <- ncol(data)
  d <- SSBtools::data_diff_groups(data, ..., 
                                  output_vars = c(diff_1_2 = paste0(diff_name, "_diff_1_2"), 
                                                  diff_2_1 = paste0(diff_name, "_diff_2_1")))
  d_new <- d[-seq_len(ncol_data)]
  new_names <- names(d_new)[colSums(!is.na(d_new)) > 0]
  comment(d) <- new_names
  d
}


candidates_ignore_vars <- function(ignore_vars, ..., crossTable) {
  candidates <- GaussSuppression::CandidatesDefault(...)
  for (j in seq_along(ignore_vars)) {
    to_ignore <- rep(FALSE, length(candidates))
    for (i in seq_along(ignore_vars[[j]])) {
      to_ignore[(crossTable[[ignore_vars[[j]][i]]])[candidates] != "Total"] <- TRUE
    }
    candidates <- c(candidates[!to_ignore], candidates[to_ignore])
  }
  candidates
}


group_message <- function(b, index, label, symbol, n) {
  count <- sum(index)
  if (count == 0L) return(NULL)
  
  i <- head(which(index), n)
  
  details <- paste(
    paste0(b$term_labels[i], "(", b$freq[i], ")"),
    collapse = ", "
  )
  
  if (count > n) {
    details <- paste0(details, ", ...")
  }
  
  setNames(paste0(count, " ", label, ": ", details), symbol)
}











