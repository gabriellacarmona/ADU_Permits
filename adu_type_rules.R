# =============================================================================
# ADU TYPE RULES
# Reads the permits of each ADU project and gives it one kind of ADU, plus tags
# for junior ADU, prefabricated and added floor area. Loaded by stage 3b of
# adu_permit_pipeline.Rmd into its own environment (adu_types).
#
# type_projects(projects, permits, read_list) is the only function the report calls.
#   projects   one row per project: root, permit_type, sub_type, use_desc, work_desc,
#              units, adu_max, jadu_max
#   permits    every permit in those projects, in date order: proj, sup (0 = original
#              permit, above 0 = supplement), PERMIT_TYPE, USE_DESC, WORK_DESC
#   read_list  projects settled by reading them (handchecks/adu_type_read_by_hand.csv)
# =============================================================================
K_GARAGE <- "Converted garage"
K_NEW    <- "New separate unit in the yard"
K_ADD    <- "Addition attached to the house"
K_INSIDE <- "Space converted inside the house"
K_OTHER  <- "Other, separate building converted"
K_LEGAL  <- "Legalizing an unpermitted unit"
K_NOT    <- "Not stated"
K_NOTADU <- "Not an ADU project"
KINDS    <- c(K_GARAGE, K_NEW, K_ADD, K_INSIDE, K_OTHER, K_LEGAL, K_NOT)

has  <- function(x, p) grepl(p, x, perl = TRUE)
swap <- function(x, p, r, all = TRUE) if (all) gsub(p, r, x, perl = TRUE) else sub(p, r, x, perl = TRUE)

# Spelling and shorthand put into one vocabulary: ADU, JADU, ADU2 (second unit), GARAGE, CONVERT, EXISTING, NEW, SFD (house), RECROOM, STORAGE, ALQ
SPELLING <- list(
  c(r"-([“”"*])-",
    r"-( )-"),
  c(r"-([‘’`])-",
    r"-(')-"),
  c(r"-(\bE-?\s?PLANS?\b[:.\-]*)-",
    r"-( )-"),
  c(r"-(EPLAN(?=[A-Z(]))-",
    r"-( )-"),
  c(r"-(\(\s*E\s*\)|\(EXIST\w*\.?\)|\bEXIST(ING|IGN|NG|\'G|G)?\b\.?|\bEXSITING\b|\bEXSIT\w*|\bEXITING\b|\bEXTG\b\.?|\bEXISITNG\b|\bEXISITING\b|(?<![A-Z])E\))-",
    r"-( EXISTING )-"),
  c(r"-(\(\s*N\s*\)|\(NEW\))-",
    r"-( NEW )-"),
  c(r"-(\bJ\.\s?A\.\s?D\.\s?U\.?|\bJR\.?\s*A\.?D\.?U\b|\bJUNIOR\s+ADU\b|\bJ-?ADU\'?S?\b|\bJ\s?UNIOR\s+ACC\w*\s+DWEL\w*(\s+UNI?TS?)?|\bJR\.?\s+ACC\w*\s+DWEL\w*(\s+UNI?TS?)?|\bJUN\w*\s+AC+\w*\.?\s+D\w+(\s+UNI?TS?)?|\bJUNIOR\s+UNIT)-",
    r"-( JADU )-"),
  c(r"-(\bA\.\s?D\.\s?U\.?(\'?S)?|\bADU\'?S?\b|\bADUS?(?=PER|LAMC|W/)|\bAC+E?S+\w*\.?\s*[/-]?\s*(DW\w*|DEW\w*|DE?WL\w*|DWG|LIVING\s+UNIT|UNIT|RESIDENTIAL)\.?(\s*UNI?TS?)?|\bACC\.?\s+(DWEL\w*|DWG)\.?(\s*UNITS?)?|\bASSES+\w*\s+DWEL\w*(\s+UNITS?)?|\bADDITIONAL DWELLING UNITS?)-",
    r"-( ADU )-"),
  c(r"-(\bSECOND DWELLING UNIT|\b2ND DWELLING UNIT|\bSECOND(ARY)? (DWELLING )?UNIT|\bSECOND DWELLING|\b2ND (DWELLING|DWLG|DWG)( UNIT)?|\bSECOND DWLG|\b2ND UNIT|\bGRANNY FLAT|\bCOMPANION UNIT)-",
    r"-( ADU2 )-"),
  c(r"-(\bCA?R?\s?PO?RTS?\b|\bCAPORTS?\b)-",
    r"-( CARPORT )-"),
  c(r"-(\bAUTO(?:MOBILE)? SHED|\bCOVER(?:ED)? PARKING|\bTUCK-?\s?UNDER\b(?! PARKING))-",
    r"-( GARAGE )-"),
  c(r"-(\bGA?RA?GE?S?\b|\bGAR\.|\bGAR\b|\bGARAGE?S?\b|\bGARGAGE\b|\bGARAE?G\b|\bGARARGE\b|\bGARAAGE\b|\bGARGE\b|\bGAREGE\b|\bGRARAGE\b|\bG\w{0,2}RAGA?\w?E?S?\b|\bGAR+A?[GR]?A?[GE]{1,2}\w?S?\b|\bGAAGE\b|\bGARAG\w{0,3}\b|\bARAGE\b|\bGAGARE\b|\bGAGE\b|\bGARG\w{1,3}\b|(?:TUCK-?\s?UNDER|COVERED|\d+|SUBTERRANEAN|EXISTING|GROUND FLOOR|GROUND LEVEL) PARKING( SPACES?| STALLS?| AREA| GARAGE| STRUCTURE)?|PARKING (?:SPACES?|STALLS?|AREA|GARAGE|STRUCTURE))-",
    r"-( GARAGE )-"),
  c(r"-(\bGARAGE\s*(INTO|TO)(?=\s))-",
    r"-( GARAGE \1 )-"),
  c(r"-((?<=[a-z\d])GARAGE)-",
    r"-( GARAGE)-"),
  c(r"-(\bDET+A?C?T?C?H?T?E?D?\b\.?|\bDET+\w{0,3}CHE?D?\b|\bDE-?\s?AT+ACHED\b|\bDETACH\w*|\bDETATCH\w*|\bDEATTACHED|\bDEATACHED|\bUNATTACHED\b|\bDET\b\.?)-",
    r"-( DETACHED )-"),
  c(r"-(\bAT+A?C?H?E?D?\b\.(?=\s)|\bAT+ACH?E?D\b|\bATTATCHED\b|\bATACHED\b|\bATT\b\.?|\bATT\'?D\b|\bATTCH\w*)-",
    r"-( ATTACHED )-"),
  c(r"-(\bCONV\w*\b\.?|\bCOVERT(ED|ING|ION)?\b|\bCOVERSION\b|\bCONERT\w*|\bCOINVERT\w*|\bCONNVERT\w*|\bCONVRT\w*|\bCOMVERT\w*|\bCOVER(?= (?:\(E\)|EXISTING|EXIST|THE) )|\bCNOVERT\w*|\bCOVNERS\w*|\bCOONVERT\w*|\bCHANGE EXISTING\b|\bCONVET\w*|\bCNVRT\w*|\bCOVNERT\w*|\bCHANGE\s+(OF\s+)?(THE\s+)?(USE|OCC\w*)( OF| FROM)?|\bCHANGE\b(?= (FROM )?(THE |EXISTING |DETACHED |ATTACHED )*(GARAGE|REC)))-",
    r"-( CONVERT )-"),
  c(r"-(\bADD\'?N\b\.?|\bADDI?TI?O?N?S?\b|\bADDITI?ONS?\b|\bADDTION\w*|\bADDITON\w*|\bADDTN\b|\bEXPAN\w*|\bEXTEN[SD]\w*|\bENLARG\w*)-",
    r"-( ADDITION )-"),
  c(r"-(\bADD(ING|ED)?\b)-",
    r"-( ADD )-"),
  c(r"-(\bS\.?\s?F\.?\s?D\.?\b\'?S?|\bS\.?F\.?R\.?\b|\bSINGLE[\s-]*FAM\w*\.?\s*(DW\w*|RES\w*|HO\w*|DWG)?\.?|\bONE[\s-]FAM\w*\s*(DWEL\w*|RES\w*)?|\b1[\s-]FAM\w*\s*(DWEL\w*|RES\w*)?|\bMAIN (HOUSE|DWELLING|RESIDENCE|BUILDING|BLDG)|\bPRIMARY (HOUSE|DWELLING|RESIDENCE)|\bRESIDENCE\b|\bHOUSE\b(?! KEEPING)|\bHOME\b(?! OFFICE))-",
    r"-( SFD )-"),
  c(r"-(\b(GUEST|POOL|CARRIAGE|BACK|REAR|WASH|GREEN) SFD\b)-",
    r"-( \1HOUSE )-"),
  c(r"-(\bREC\.?R?E?A?T?I?O?N?A?L?\.?\s*-?/?\s?R(OO)?MS?\b\.?|\bRECREATION\w*(\s*ROOM)?|\bRUMPUS( ROOM)?|\bPLAY\s?ROOM|\bGAME ROOM)-",
    r"-( RECROOM )-"),
  c(r"-(\bSTORAGE?S?\b|\bSTOR\.)-",
    r"-( STORAGE )-"),
  c(r"-(\bACC\w*\s+LIVING\s+QUARTERS?|\bA\.?L\.?Q\.?\b|\bSERVANT\'?S? QUARTERS?|\bLIVING QUARTERS?)-",
    r"-( ALQ )-"),
  c(r"-(\s+)-",
    r"-( )-"))

# Words for the unit and for a garage
UNIT <- r"-((?:JADU|ADU2|ADU))-"
GAR <- r"-((?:GARAGE|CARPORT))-"

# Garages that are only context (the ADU is over, next to or built with one; a garage that stays or is demolished)
GARAGE_CONTEXT <- list(
  c(paste0(r"-(\bDEMO\w* PORTION OF (?:THE |EXISTING |DETACHED |ATTACHED )*)-", GAR, r"-((?=[^.;]{0,15}CONVERT REMAIN))-"), r"-( CONVERT GARAGE )-"),
  c(paste0(r"-(\b(ABOVE|OVER|ON TOP OF|ATOP|ON|ABV|UPON|BELOW|BEHIND|NEXT TO)\b (?:OF )?(?:THE |A |AN |EXISTING |NEW |DETACHED |ATTACHED |PROPOSED |TOP OF |LEVEL |SFD |TWO |ONE |\(?\w\)?[- ]CAR |\d[- ]?CAR |TWO[- ]CAR |ONE[- ]CAR |\d+[-X\' "]*|SF )*)-", GAR), r"-( ABOVEGAR )-"),
  c(paste0(r"-(\b(W/|WITH|W|HAVING|WI?TH AN?|INCLUD\w*|AND|&|PLUS|\+)\s?/?\s?(?:THE |A |AN |EXISTING |PORTION OF )*NEW (?:ATTACHED |DETACHED |PROPOSED |TWO |ONE |2 |1 |\d[- ]CAR |TWO[- ]CAR |ONE[- ]CAR |\w+[- ]CAR )*)-", GAR), r"-( WITHGAR )-"),
  c(paste0(r"-(\bW(?:/|ITH|\.)\s?(?:AN? |THE )?(?:EXISTING |ATTACHED |DETACHED |\w+[- ]CAR |CAR )*)-", GAR, r"-((?! (?:CONVER|BEING|TO BE|TO NEW ADU|TO ADU|INTO)))-"), r"-( WITHGAR )-"),
  c(paste0(GAR, r"-([^.;]{0,25}? (TO REMAIN\b|REMAINS?\b|(IS |TO BE )?UNCHANGED|TO STAY|NOT A PART|NOT PART))-"), r"-( KEEPGAR )-"),
  c(paste0(r"-(\b(NEW|REPLACEMENT|PROPOSED) (?:ATTACHED |DETACHED |\w+[- ]CAR |CAR |\d+ )*)-", GAR, r"-((?! CONVERT))-"), r"-( NEWGAR )-"),
  c(paste0(r"-(\bDEMO\w*\.?(?: OF)?(?: AN?| THE)?[^.,;&]{0,30}? )-", GAR), r"-( DEMOGAR )-"),
  c(paste0(r"-(\bATTACHED TO (?:THE |AN? |EXISTING |DETACHED |ATTACHED |REAR |\w+[- ]CAR )*)-", GAR), r"-( ATTGAR )-"))

# Words for a conversion
CONV <- r"-(\bCONVERT\b)-"
REWORK <- r"-(\b(?:LEGALIZ\w*|TURN|TRANSFORM\w*|MODIFY|RECONSTRUCT\w*|RENOVAT\w*|REMODEL\w*|ALTER\w*|REBUILD|REPURPOS\w*)\b)-"

# A garage or carport becomes the unit
GARAGE_CONVERTED <- c(
  paste0(CONV, r"-([^.;]{0,30}?EXISTING\s+PARKING)-"),
  paste0(r"-(\bENCLOS\w*[^.;]{0,40}?)-", GAR, r"-([^.]{0,120}?(?:TO|INTO|AS|FOR) (?:AN? |NEW |CREATE )*)-", UNIT),
  paste0(r"-(\bCHANGE\b[^.;]{0,40}?)-", GAR, r"-([^.;]{0,30}? (?:TO|INTO) (?:AN? |NEW )*)-", UNIT),
  paste0(GAR, r"-(\b(?:[^.;]|\.\d){0,90}?(?:TO BE )?CONVERT (?:TO|INTO) (?:AN? |NEW )*)-", UNIT),
  paste0(r"-(DEMO\w* PORTION OF (?:EXISTING )*)-", GAR, r"-([^.;]{0,15}CONVERT REMAIN)-"),
  paste0(CONV, r"-((?:(?!\b(?:INTO|TO)\b(?! (?:AND|&|THE EXIST|EXIST|EXISTING))).){0,170}?)-", GAR),
  paste0(GAR, r"-((?:(?!\b)-", UNIT, r"-(\b|SFD).){0,60}? )-", CONV),
  paste0(CONV, r"-( (?:TO|INTO)? ?(?:AN? |NEW |ONE |\d )*(?:DETACHED |ATTACHED )?)-", UNIT, r"-([^.]{0,30}? FROM [^.]{0,40}?)-", GAR),
  paste0(GAR, r"-(S?\)?[^.;]{0,55}? (?:IN ?TO|TO|2|AS|FOR)\s(?:BE |BECOME |CREATE |PROVIDE |MAKE )?(?:AN? |THE |ONE |TWO |NEW |\(?\d+\)? |[\d\'"X.\- ]+|SQ\w*\.? |FT\.? |S\.?F\.? |DETACHED |ATTACHED |\d-STORY |TWO STORY |PROPOSED |LEGAL )*)-", UNIT),
  paste0(UNIT, r"-([^.;]{0,20}? (?:FROM|OUT OF|IN|WITHIN|INSIDE) (?:AN? |THE |PORTION OF |PART OF |EXISTING |DETACHED |ATTACHED |\w+[- ]CAR )*)-", GAR),
  paste0(REWORK, r"-([^.;]{0,40}?)-", GAR, r"-([^.;]{0,40}?(?:TO|INTO|AS) (?:AN? |NEW )*)-", UNIT),
  paste0(r"-(\b(?:UTILIZ|USING|REPURPOS)\w*[^.;]{0,40}?)-", GAR),
  paste0(GAR, r"-( ?[/&-]? ?(?:TO )?)-", UNIT, r"-( CONVERT)-"),
  paste0(CONV, r"-( (?:TO|INTO) (?:AN? |NEW )*)-", UNIT, r"-( (?:THE |OF |AN? |EXISTING |DETACHED |ATTACHED )*)-", GAR))

# A garage becomes something other than the unit
GARAGE_TO_ROOM <- paste0(CONV, r"-([^.;]{0,60}?)-", GAR, r"-([^.;]{0,40}? (?:IN ?TO|TO) (?:AN? |THE |NEW |EXISTING |\(?\d\)? |MASTER |PART OF |HABITABLE |ADDITION(?:AL)? )*(BED|BATH|STORAGE|FAMILY|LIVING|RECROOM|OFFICE|LAUNDRY|DEN|KITCHEN|GYM|STUDY|PORTION|SFD|DUPLEX|MASTER))-")
GARAGE_TO_STORAGE <- paste0(CONV, r"-([^.;]{0,60}?)-", GAR, r"-((?:(?!)-", UNIT, r"-(|CONVERT)[^;]){0,60}? (?:IN ?TO|TO) (?:AN? |THE |NEW |EXISTING )*(?:STORAGE|RECROOM)(?! (?:AND|&|\+|/) (?:AN? |NEW )*)-", UNIT, r"-())-")

# Separate buildings and rooms
ACCESSORY <- r"-((?:RECROOM|STORAGE|WORK ?SHOP|SHOP|SHED|BARN|STABLE|GUEST ?HOUSE|POOLHOUSE|POOL HOUSE|CABANA|BACKHOUSE|REARHOUSE|CARRIAGEHOUSE|GREENHOUSE|ALQ|ACCESSORY (?:BUILDING|BLDG|STRUCTURE)|STUDIO|OFFICE|GYM|OUTBUILDING|HOBBY|TOOL|ACC\w* ST\w*))-"
INTERIOR <- r"-((?:BED ?ROOMS?|BATH ?ROOMS?|BASEMENT|CRAWL|ATTIC|LIVING|FAMILY ROOM|DEN|DINING|KITCHEN|LAUNDRY|LOWER (?:LEVEL|FLOOR)|FIRST FLOOR|1ST FLOOR|GROUND FLOOR|2ND FLOOR|SECOND FLOOR|UPPER|INTERIOR|HABITABLE|SFD|DUPLEX|APARTMENT|APT|UNIT|ROOM|LOBBY|PORCH|PATIO|SUNROOM|SPACE|AREA|FLOOR|PORTION|PART|CLOSET|BUILDING|BLDG|DWELLING|STRUCTURE|MEZZANINE|RETAIL|COMMERCIAL))-"

# Any conversion into a unit
ANY_CONVERSION <- paste0(CONV, r"-(|EXISTING [^.;]{0,50}? (?:TO|INTO) (?:AN? |NEW |ONE ?\(?1?\)? )*)-", UNIT, r"-(|\bLEGALIZ\w*|)-", UNIT, r"-([^.;]{0,20}? (?:IN|WITHIN|INSIDE|FROM) (?:AN? |THE |PORTION OF |PART OF )*(?:EXISTING|SFD|BASEMENT|DUPLEX|APARTMENT)|\bUNPERMITTED\b|)-", REWORK, r"-([^.;]{0,60}?(?:TO|INTO|AS) (?:AN? |NEW )*)-", UNIT)

# Wording for a separate building, for an attached one, and for the main building
SEPARATE <- r"-(DETACHED(?! SFD)|SEPARATE (?:BUILDING|STRUCTURE|ADU)|\bREAR (?:BUILDING|BLDG|YARD|STRUCTURE)|GUESTHOUSE|GUEST HOUSE|POOLHOUSE|POOL HOUSE|BACKHOUSE|REARHOUSE|CABANA|\bSHED\b|\bBARN\b|STABLE|FREE ?STANDING|ACCESSORY (?:BUILDING|BLDG|STRUCTURE)|BUILDING \(?B\b)-"
ATTACHED <- paste0(r"-(ATTACHED (?:TO (?:THE |EXISTING |REAR OF |BACK OF |AN? |ONE-STORY |1-STORY |2-STORY |TWO-STORY |ONE STORY |1 STORY |2 STORY )*(?:SFD|DUPLEX|DWELLING|APARTMENT)|(?:NEW |ONE |1-STORY |2-STORY |TWO STORY |2 STORY |1 STORY |[\d\'"X.\- ]+|SQ\w* |FT |SF )*)-", UNIT, r"-(|RECROOM|STORAGE|ALQ|GUEST|OFFICE|WORK ?SHOP|LAUNDRY|PATIO|UNIT|ADDITION))-")
MAINBLD <- r"-((?:SFD|DUPLEX|TRIPLEX|FOURPLEX|APARTMENTS?|APT|MULTI[- ]?(?:FAMILY|UNIT|RESIDENTIAL)|DWELLING|CONDO\w*))-"
QUAL <- r"-((?:THE |AN? |EXISTING |REAR OF |FRONT OF |SIDE OF |BACK OF |MAIN |FRONT |PRIMARY |\(?\d+\)?[- ]?(?:STORY|STORIES|UNITS?)[ ,]*|(?:ONE|TWO|THREE|SINGLE)[- ]STORY |LEGAL |PERMITTED |ATTACHED |OF )*)-"
IN_MAIN <- paste0(r"-(\bMFD\b|\bMFR\b|(?:PORTION|PART|FLOOR|LEVEL|AREA|SPACES?|INTERIOR|SF|FEET|FT|FT\.|ROOMS?|HALF|REMODEL\w*|ALTERATION\w*) (?:OF |TO |IN |WITHIN |AT ))-", QUAL, MAINBLD, r"-(|\b(?:WITHIN|INSIDE|IN|INTO) )-", QUAL, r"-((?<!INTO ))-", MAINBLD, r"-(|(?:ABOVE|OVER|UNDER|BELOW|ON TOP OF) )-", QUAL, MAINBLD, r"-(|\b(?:ADD|ADDITION)\b[^.;]{0,60}? TO )-", QUAL, MAINBLD, r"-(|\bBASEMENT\b|\bLOBBY\b|\bATTIC\b|\bCRAWL|UNDER ?FLOOR|PORTION OF (?:EXISTING )?(?:DWELLING|LIVING|(?:1ST|2ND|FIRST|SECOND|GROUND|LOWER) FLOOR)|(?:OF|FROM|IN) )-", QUAL, r"-(MULTI[- ]?FAMILY|FROM )-", QUAL, r"-(DUPLEX|\d+[- ]?UNITS? (?:APARTMENT|BUILDING|MULTI|BLDG)|MULTI-?\s?FAMILY B|APARTMENT B|(?:OF|ON|AT|IN|TO) )-", QUAL, r"-((?:APARTMENT|DUPLEX)|BREEZEWAY)-")
INSIDE_ROOM <- r"-(BED ?ROOMS? |BEDRM|FAMILY ROOM|LIVING ROOM|LIVABLE|LIVING SPACE|HABITABLE|MASTER)-"

# The whole existing house becomes the ADU
WHOLE_HOUSE <- r"-(^(?:[^.;]{0,40}(?:&|AND) )?CONVERT OF (?:THE |AN? |EXISTING )*(?:1-STORY |ONE-STORY )?SFD (?:TO|INTO) (?:AN? |NEW )*ADU|\bCONVERT\b (?:THE |AN? |EXISTING |[\d\'"X.\- ]+|SQ\w*\.? |FT\.? |SF |1-STORY |ONE[- ]STORY |TWO[- ]STORY |2-STORY |DETACHED |FRONT |REAR )*SFD (?:TO|INTO) (?:AN? |BE |BECOME |NEW |DETACHED |ONE )*ADU)-"
ADDED_TO_GARAGE <- r"-((?:ADU|ADDITION|ADD)\b[^.;]{0,90}? (?:ATTACHED )?TO (?:THE |AN? |EXISTING |DETACHED |REAR OF |SIDE OF |[\d\'"X.\- ]+|\(?\w+\)?[- ]CAR |SF |SQ\w* )*GARAGE)-"
NEW_WORK <- r"-(\bNEW\b|\bPROPOSED?\b|\bCONSTRUCT\w*|\bBUILD\b|\bERECT|\bADD\b|\bADDITION\b)-"
NEW_MAIN <- r"-(\bNEW\b[^.;]{0,60}(?:SFD|DUPLEX|APARTMENT|TOWNHO|MULTI-?FAMILY|\bAPT)|\bREBUILD)-"

# LADBS use types that are a separate building
SEPARATE_USES <- c("Accessory Dwelling Unit", "Garage - Private", "Accessory Living Quarters", "Recreation Room", "Carport", "Storage Building", "Accessory Building (to permitted use)", "Miscellaneous Bldg/Structure", "State Approved Dwelling/Mobile Home")

# What is converted is not the unit
CONVERTED_TO_OTHER <- paste0(CONV, r"-((?:(?!)-", UNIT, r"-(|CONVERT)[^.;]){0,60}? (?:IN ?TO|TO) (?:AN? |THE |NEW |EXISTING |\d-STORY |THREE-?STORY |TWO-?STORY )*(?:RECROOM|STORAGE|DUPLEX|BED ?ROOM|PART OF (?:THE |EXISTING )*SFD|\d[- ]CAR GARAGE)(?! (?:AND|&|\+|/|WITH|W/) (?:AN? |NEW |\d+ SF |\d-STORY |DETACHED )*)-", UNIT, r"-()|)-", CONV, r"-((?: FROM)? SFD (?:TO|INTO) (?:AN? )?DUPLEX|)-", CONV, r"-( OF (?:EXISTING )*STORAGE(?=\W*(?:$|PER)))-")
LEGAL_WORDS <- r"-(\bLEGALIZ\w*|\bUNPERMITTED\b|\bPERMITTING\b)-"
PART_OF_MAIN <- paste0(r"-((?:PORTION|PART|FLOOR|LEVEL)\)? (?:OF )(?:THE |AN? |EXISTING |\d-STORY |ONE[- ]STORY |TWO[- ]STORY )*)-", MAINBLD, r"-(|MIXED USE|APARTMENT(?!.*DETACHED )-", UNIT, r"-()|FROM UNIT|(?:1ST|2ND|FIRST|SECOND|GROUND) FLOOR[^.;]{0,30} OF (?:THE |EXISTING )*)-", MAINBLD)
PORTION_FOR_UNIT <- paste0(r"-((?<!REMOVE )PORTION OF (?:THE |EXISTING )*)-", MAINBLD, r"-([^.;]{0,60}?(?:WILL BE|FOR|TO BE)[^.;]{0,20}?)-", UNIT)
WHOLE_HOUSE_GARAGE <- paste0(CONV, r"-( (?:THE |EXISTING )*SFD (?:AND|&) (?:THE |EXISTING |ATTACHED )*GARAGE (?:TO|INTO) (?:AN? |NEW )*)-", UNIT)

# Prefabricated or manufactured unit
PREFAB <- r"-((?i)\bPRE-?\s?FAB|\bMANUFACTURED (?!TRUSS|WOOD|GUARD|STON|ROOF|LUMBER|JOIST|PER)|\bMODULAR|FACTORY[\s-]*BUILT|\bMOBILE\s?HOME|\bHCD\b|\bRADCO\b|\bRAD-?\d|FACTORY HOUS|\bFBH\b|\bPRE-?\s?APPROVED FACTORY|\bSHIPPING CONTAINER|\bCONTAINER HOME|\bABODU\b|\bCOVER ADU|\bVILLA HOMES|\bCONNECT HOMES|\bLIVINGHOMES|\bSTATE APPROVED)-"
RESTATE <- r"-((?i)(WORK|SCOPE|PROJECT|PERMIT)\W+(OF WORK\W+)?DESC\w*|DESCRIPTION|SCOPE|TO READ|CHANGE\w* (FROM|TO)|INSTEAD|REVISE TO|CONVERT|CONVERSION|DETACHED|NEW)-"

# Legalizing a unit that was built without a permit, and unpermitted work that is not the unit
UNPERMITTED <- r"-((?:UN-?\s?PER?MI?T+ED|NON-?\s?PERMITT?ED|ILLEGAL))-"
LEGALIZE <- r"-((?:LEGALI[SZ]\w*|LEGALZE|LAGALIZE|LEGARLIZE))-"
UNPERMITTED_GONE <- c(
  paste0(r"-((?:DEMO\w*|REMOV\w*|CANCEL\w*)(?: THE| EXISTING| OF| ENTIRE| PORTION| ALL)*[^.;,]{0,45}?)-", UNPERMITTED, r"-((?![^.;]{0,120}?(?:CONVERT|TO (?:AN? |NEW )*)-", UNIT, r"-()))-"),
  paste0(UNPERMITTED, r"-([^;]{0,90}?TO BE (?:REMOVED|DEMO\w*))-"),
  paste0(LEGALIZE, r"-(\W+(?:[\d\'"X.\- ]+|EXISTING |THE |WOOD |AT |REAR |SMALL )*(?:SHED|CLOSET|LAUNDRY|SUNROOM|DECK|PORCH|PATIO|CARPORT)\b)-"),
  r"-(CARPORT TO LEGALIZE)-",
  r"-(TO LEGALIZE ADDITIONAL FLOOR AREA)-",
  r"-(GARAGE EXTENSION)-")
BUILT_BEFORE <- paste0(r"-(PERMITTING OF (?:AN? )?[^.;]{0,30})-", UNIT, r"-([^.;]{0,20} CONSTRUCTED BEFORE)-")

# State law sections for legalizing a unit
LEGALIZE_LAW <- r"-(AB\s?-?2533|66332|65852\.23)-"
VOID_ONLY <- r"-((?i)^\W*(?:E-?PLAN\W*)?(?:VOID|WITHDRAWN|CANCEL\w*|APPLICATION WITHDRAWN[^.]*|SCOPE REMOVED[^.]*)\W*$)-"

# Open yard space, additions to an ADU that already exists
YARD_SPACE <- paste0(r"-(CONVERT\b(?:(?!GARAGE|SFD|ROOM)[^.;]){0,30}?\b(?:COURTYARD|OPEN SPACE|YARD)\b[^.;]{0,15}?(?:TO|INTO) (?:AN? |NEW )*)-", UNIT)
ADD_TO_EXISTING <- paste0(r"-((?:ADDITION|ADD)\b(?:(?!)-", UNIT, r"-(|SFD|CONVERT|GARAGE).){0,40}? TO (?:THE |AN? |REAR OF |EXISTING |PERMITTED )*EXISTING (?:PERMITTED |DETACHED |ATTACHED |\d-STORY |APPROVED )*(?:ADU2?|JADU)\b(?!\s*/| ADDITION))-")
MAKES_UNIT <- r"-(CONVERT|(?:NEW|PROPOSED?|CREATE|BUILD|CONSTRUCT\w*)\b[^.;]{0,50}?(?<!EXISTING )(?:ADU|JADU)|FOR (?:AN? |NEW )*(?:ADU|JADU)|(?:ADU|JADU) ADDITION)-"

# Second look at conversions first read as a separate building
HOUSE_W <- r"-((?:SFD|DWELLI+NG|DWG|DWELL\w*|DUPLEX|RESID\w*))-"
FILL <- r"-((?:[\d\'"X.,()\-/]+ |SQ\w*\.? |FT\.? |SF |S\.F\. |IRR\w*\.? |SHAPED? |THE |AN? |OF |EXISTING |\d-STORY |ONE[- ]STORY |TWO[- ]STORY |1 STORY |2 STORY |ONE |TWO |STORY |ATTACHED |REAR |FRONT |ENTIRE |WHOLE |\d+ BED ?ROOM )*)-"
DETACHED_W <- r"-(\bDETACHED\b|SEPARATE|GUEST|POOL|CABANA|\bSHED\b|\bBARN\b|CHICKEN|RABBIT|POULTRY|GREENHOUSE|ACCESSORY (?:BUILDING|BLDG|STRUCTURE)|REARHOUSE|BACKHOUSE|ABOVEGAR|\bALQ\b|(?:SFD|DWELLING)[^.;]{0,15} AT (?:THE )?REAR|REAR (?:\d-STORY |ONE-STORY )?(?:SFD|DWELLING|UNIT|BUILDING|BLDG))-"
INSIDE_W <- c(
  paste0(r"-(CONVERT\b)-", r"-([^.;]{0,30}?\b(?:PORTION|POR\.?|PART|HALF)\b[^.;]{0,40}?\b(?:OF|IN) )-", FILL, HOUSE_W),
  paste0(r"-(CONVERT\b[^.;]{0,30}?\b(?:1ST|2ND|FIRST|SECOND|LOWER|UPPER|GROUND|THIRD|3RD)[- ](?:FLOOR|STORY|LEVEL)(?: LEVEL| AREA)?(?: OF )-", FILL, HOUSE_W, r"-())-"),
  paste0(r"-(CONVERT\b )-", FILL, r"-((?:1ST|2ND|FIRST|SECOND|LOWER|UPPER|GROUND|THIRD|3RD)[- ](?:FLOOR|STORY|LEVEL)(?: LEVEL| AREA)? (?:TO|INTO) )-"),
  paste0(r"-(CONVERT\b )-", FILL, r"-((?:MASTER |FAMILY ROOM|BED ?ROOMS?|BEDRM|DEN\b|DINING|LIVING ROOM|STUDY|CR[OA]WL|BASEMENT|ATTIC|UNDER ?FLOOR))-"))
GARAGE_LOOSE <- c(
  paste0(r"-(CONVERT\b(?:(?!\b(?:TO|INTO)\b)[^.;]){0,60}?GARAGE\b[^.;]{0,60}? (?:TO|INTO) (?:AN? |NEW |EXISTING )*(?:\d |ONE |TWO )?BED ?ROOMS?[^.;]{0,25})-", UNIT),
  r"-((?:PARTIAL\w*|PORTION|PART)[^.;]{0,30}(?:DEMO\w*|REMOV\w*)[^.;]{0,25}GARAGE[^;]{0,110}?CONVERT (?:IT |AND ADD )?(?:TO|INTO|ADU))-",
  r"-((?:DEMO\w*|REMOV\w*)[^.;]{0,25}(?:PARTIAL|PORTION|PART)[^.;]{0,25}GARAGE[^;]{0,110}?CONVERT (?:IT |AND ADD )?(?:TO|INTO|ADU))-",
  paste0(r"-(CONVERT\b )-", FILL, r"-((?:PRO?R?TION OF )?)-", FILL, r"-((?:\w+ ?-? ?CAR )?GARAGE\b(?![^.;]{0,20}(?:TO|INTO) (?:AN? |NEW |\d )*(?:STORAGE|RECROOM|LAUNDRY)))-"),
  paste0(r"-(CONVERT\b )-", FILL, r"-((?:1ST FLOOR |GROUND FLOOR )?PARKING\b)-"))


# ---- Reading one description --------------------------------------------------
# One spelling for each word, in capitals
norm <- function(x) {
  u <- unique(x); t <- paste0(" ", swap(u, r"-((?i)\b(e-?plan)(?=[A-Z]))-", " "))
  t <- swap(t, r"-((?<=[a-z.):\d])(?=[A-Z]{3,})|(?<=[A-Z]{3})(?=[A-Z][a-z]{3,}))-", " ")
  t <- toupper(swap(t, r"-((?i)\bgarage(?=into|to\b))-", "garage "))
  t <- swap(t, r"-((?<=[A-Z])(?=\(E\)|\(N\)))-", " ")
  for (s in SPELLING) t <- swap(t, s[1], s[2])
  trimws(t)[match(x, u)]
}
drop_context <- function(t) { for (s in GARAGE_CONTEXT) t <- swap(t, s[1], s[2]); t }

# Code sections: +1 for a unit in or attached to the main building, -1 for a detached one
code_loc <- function(t) {
  s <- has(t, r"-(A\.?\s?33\.?\s?\(?\s?C\s?\)?[\s\-,&.AND]*\(?\s?E\s?\))-") -
    has(t, r"-(A\.?\s?33\.?\s?\(?\s?C\s?\)?[\s\-,&.AND]*\(?\s?D\s?\))-") -
    has(t, r"-(66323\s?\(A\)\s?\((2|4)\)|65852\.2\s?\(E\)\s?\(1\)\s?\((B|D)\)|A\.?\s?33\.?\s?\(B\)\s?\(1\))-") +
    has(t, r"-(66323\s?\(A\)\s?\(3\)|65852\.2\s?\(E\)\s?\(1\)\s?\(C\)|65852\.22\b|66333)-")
  pmax(-1, pmin(1, s))
}
# Where the unit is: above 0 the main building, below 0 a separate building. Adds up the wording, the use type and the code section.
locate <- function(t, use) {
  t <- swap(t, r"-(\b(?:DEMO\w*|REMOV\w*)[^.,;&]{0,30}? GARAGE(?! AND CONVERT))-", " ")
  main <- has(t, IN_MAIN); sep <- has(t, SEPARATE)
  w <- 3 * has(t, ATTACHED) + 2 * has(t, INSIDE_ROOM) + 4 * main -
    3 * (sep & !(main & !has(t, "DETACHED (?!GARAGE)|GUEST|SHED|HOUSE")))
  w <- ifelse(has(t, ADDED_TO_GARAGE) & !has(t, "SFD|DUPLEX|APARTMENT|ATTACHED GARAGE"), -3, w)
  u <- ifelse(is.na(use), 0, ifelse(use %in% SEPARATE_USES, -2, 2)); k <- code_loc(t)
  w + u + 0.8 * k
}

# One kind per description. The tests run in order and the first that fits decides; `rule` records which one.
read_kind <- function(txt, ptype, use) {
  n <- length(txt); kind <- detail <- rule <- rep(NA_character_, n); open <- rep(TRUE, n)
  settle <- function(cond, k, r, d = "") {
    i <- open & cond; k <- rep_len(k, n); d <- rep_len(d, n)
    kind[i] <<- k[i]; rule[i] <<- r; detail[i] <<- d[i]; open[i] <<- FALSE
  }
  t <- norm(txt); s <- locate(t, use); is_sep_use <- !is.na(use) & use %in% SEPARATE_USES
  g <- swap(drop_context(t), paste0(r"-((?<!DE)\bATTACHED (GARAGE |CARPORT )?TO (?:THE |AN? |EXISTING |REAR OF )*)-", MAINBLD, r"-((?=[^.;]*?(?:TO|INTO) ))-"), r"-(ATTACHED \1)-")
  new <- endsWith(ptype, "New"); add <- endsWith(ptype, "Addition"); conv <- has(g, CONV)
  names_garage <- has(t, paste0(GAR, "|GAR ")); names_main <- has(t, MAINBLD)
  adds <- add | has(g, r"-(\bADD\b|\bADDITION\b)-")
  s <- ifelse(conv & has(g, PART_OF_MAIN), pmax(s, 2), s)
  s <- ifelse(conv & has(t, r"-(65852\.?2\s*(?:\(E\)|EXISTING)\s*\(1\)\s?\(C\)|66323\s?\(A\)\s?\(3\))-") & !has(t, SEPARATE), pmax(s, 1), s)
  s <- ifelse(has(t, "JADU") & !has(t, "DETACHED|WORK ?SHOP|ACCESSORY STRUCTURE|ACCESSORY BUILDING") & s <= 0, 1, s)

  # The whole existing house and its garage become the ADU
  settle(has(g, WHOLE_HOUSE_GARAGE), K_OTHER, "whole")

  # A garage or carport becomes the ADU, unless what it becomes is storage or a room and the ADU is something else
  any_garage <- function(x) { r <- rep(FALSE, length(x)); for (p in GARAGE_CONVERTED) r <- r | has(x, p); r }
  gar <- any_garage(g)
  settle(gar & has(g, paste0(r"-(PORTION (?:TO|INTO) (?:AN? |NEW )*)-", UNIT)), K_GARAGE, "garage")
  to_room <- has(g, GARAGE_TO_ROOM); i <- gar & has(g, GARAGE_TO_STORAGE) & !to_room
  rest <- swap(g, GARAGE_TO_STORAGE, " ", all = FALSE)
  gar[i & !has(rest, CONV) & has(rest, paste0(r"-((NEW|\bADD|ADDITION|PROPOSED)[^;]{0,80})-", UNIT, "|", UNIT, "[^;]{0,20}ADDITION"))] <- FALSE
  rest <- swap(g, GARAGE_TO_ROOM, " ", all = FALSE)
  gar[gar & to_room & !any_garage(rest) & has(rest, paste0(r"-((NEW|\bADD|ADDITION|CONVERT|LEGALIZ)[^.;]{0,80})-", UNIT))] <- FALSE
  gar[new & !conv] <- FALSE
  gar[gar & !has(g, paste0(CONV, r"-(|\bINTO\b|LEGALIZ|REMODEL|TURN|REPLAC|CHANGE)-")) & has(g, r"-(\b(ADD|ADDITION)\b[^.;]{0,90}? (TO|OF|ONTO) [^.;]{0,60}?GARAGE)-")] <- FALSE

  settle(has(g, WHOLE_HOUSE) & !has(g, "NEW ATTACHED|ATTACHED ADU"), K_OTHER, "whole")
  settle(gar, K_GARAGE, "garage")

  # New-building permits
  settle(new & has(g, r"-(\b(?:ADD|ADDITION)\b[^.;]{0,60}? TO (?:THE |AN |REAR OF )*EXISTING (?:[\w\-]+ ){0,2}(?:SFD|DUPLEX|APARTMENT))-"), K_ADD, "add")
  with_main <- ifelse(is.na(use), has(t, NEW_MAIN) & !has(t, SEPARATE),
    ifelse(is_sep_use, has(t, r"-(\bNEW\b[^.;]{0,80}(SFD|DUPLEX|APARTMENT)[^.]{0,80}(WITH|W/|AND|&|\+)[^.]{0,60}ADU)-"),
      !(has(t, r"-(\bADU2\b)-") & !has(t, r"-(\bADU\b|JADU)-")) & !(has(t, paste0("DETACHED (?:NEW |[12]-STORY |2 STORY )*", UNIT)) & !has(t, NEW_MAIN))))
  settle(new, K_NEW, "new", ifelse(with_main, "Built with a new main building", ""))

  # Wording that settles it: a basement or crawl space, or no floor area added
  settle(has(g, paste0("(?:BASEMENT|CRAWL ?SPACE) ", UNIT, "|", UNIT, " (?:IN|WITHIN|INSIDE) (?:THE |AN? |EXISTING )*(?:BASEMENT|CRAWL)")) |
           (s > 0 & has(t, r"-(\bNO ADDITION(?:AL)? (?:FLOOR AREA|SQ|SF|AREA))-")), K_INSIDE, "conv")

  # The ADU is added; what is converted is something else
  h <- swap(g, CONVERTED_TO_OTHER, " ")
  i <- h != g & adds & !has(g, paste0(r"-(REMAINING|INTERIOR \d|INTERIOR WALL|PORTION TO (?:AN? )?)-", UNIT)) & !has(h, CONV) &
    has(h, paste0(r"-((?:NEW|\bADD|ADDITION|PROPOSED)[^;]{0,90})-", UNIT, "|", UNIT, "[^.;]{0,30}(?:ADDITION|2ND FLOOR|SECOND FLOOR)"))
  settle(i & has(h, paste0("(?:STORAGE|RECROOM) (?:TO|INTO) (?:AN? |NEW )*", UNIT)), K_OTHER, "conv")
  settle(i & s > 0, K_ADD, "add")
  settle(i, K_NEW, "add", "Built onto a garage or other building")
  settle(!conv & has(g, PORTION_FOR_UNIT), K_INSIDE, "conv")

  # A unit that is already there is being permitted and no space is named
  i <- !conv & has(g, LEGAL_WORDS); k <- swap(g, r"-((?:REMOV\w*|DEMO\w*) (?:EXISTING )?UNPERMITTED[^.;]*)-", "")
  gone <- i & !has(k, LEGAL_WORDS); g <- ifelse(gone, k, g)
  i <- i & !gone & !has(k, paste0(ACCESSORY, "|BASEMENT|ATTIC|CRAWL|PATIO|BED ?ROOM|WITHIN|INSIDE|PORTION|JADU|LOWER LEVEL| IN (?:AN? |THE )?(?:EXISTING )?", MAINBLD, "|(?:TO|INTO|AS|FOR) (?:AN? |NEW )*", UNIT))
  settle(i & has(k, paste0(r"-((?<!DE)\bATTACHED (?:EXISTING |UNPERMITTED )*)-", UNIT, "|", UNIT, " (?:ADDITION|ATTACHED)|TO (?:THE |EXISTING )*", MAINBLD)) & (s > 0 | is.na(use)), K_ADD, "legal")
  settle(i, K_NOT, "legal")

  # Any other conversion: inside the main building or in a separate one
  i <- has(g, CONV) | has(g, ANY_CONVERSION)
  settle(i & s > 0, K_INSIDE, "conv")
  settle(i & (has(g, ACCESSORY) | has(g, SEPARATE) | has(g, INTERIOR) | has(g, r"-(PHOTO|STUDY|TRELLIS|COMMUNITY|\bSTORE\b|CHILD|CHURCH|CHICKEN|COOP|ADU2|OFFICE|HOUSE|LAUNDRY|KENNEL|LIBRARY)-")), K_OTHER, "conv")
  settle(i, K_NOT, "conv?")

  # Additions: over or beside a garage, to a separate building, or to the house
  i <- has(g, "ABOVEGAR") & (add | has(g, NEW_WORK))
  settle(i & ((s > 0 & (names_main | !is_sep_use)) | (has(toupper(txt), "ATTACHED") & s > -3 & !is.na(use) & !is_sep_use)), K_ADD, "above")
  settle(i, K_NEW, "above", "Built onto a garage or other building")
  settle(adds & names_garage & !names_main & code_loc(t) <= 0 & is_sep_use, K_NEW, "add", "Built onto a garage or other building")
  i <- add | has(g, r"-(\bADDITION\b|\bADD\b)-")
  settle(i & s > 0, K_ADD, "add")
  settle(i & has(t, paste0(UNIT, "|", GAR)), K_NEW, "add", ifelse(names_garage, "Built onto a garage or other building", ""))
  settle(i, K_NOT, "add?")
  settle(has(g, paste0(r"-(\bNEW\b[^.;]{0,50}?)-", UNIT)) & (s < 0 | has(g, SEPARATE)) & !has(g, "EXISTING"), K_NEW, "altnew")
  settle(endsWith(ptype, "Repair") & s > 0 & has(g, r"-(\b(NEW|CREATE|PROPOSED|INTERIOR|REMODEL)\b)-") & has(g, UNIT), K_INSIDE, "altint")
  settle(TRUE, K_NOT, "none")
  data.frame(kind, detail, rule)
}
# The same, reading each distinct description once
read_all <- function(txt, ptype, use) {
  key <- paste(txt, ptype, use, sep = "\r"); i <- !duplicated(key)
  read_kind(txt[i], ptype[i], use[i])[match(key, key[i]), ]
}

# ---- Second look and legalized units ------------------------------------------
second_look <- function(n, sub_type) {     # conversions first read as a separate building
  sep <- has(n, DETACHED_W); any_of <- function(ps) Reduce(`|`, lapply(ps, function(p) has(n, p)))
  apt <- sub_type %in% "Apartment" & !sep & !has(n, SEPARATE) &
    !has(n, r"-(66323\s?\(A\)\s?\((?:2|4)\)|\(1\)\s?\((?:B|D)\)|EXISTING ADU|ADUS? INTO|ADU (?:TO|INTO) |\bBLDG|DUPLEX|SFD|ABOVE|OVER)-")
  ifelse(any_of(GARAGE_LOOSE), K_GARAGE, ifelse((any_of(INSIDE_W) & !sep) | apt, K_INSIDE, K_OTHER))
}
is_legalizing <- function(n) {
  p <- paste0(UNPERMITTED, "|", LEGALIZE); first <- has(n, p); m <- n
  for (g in UNPERMITTED_GONE) m <- swap(m, g, " ")
  ifelse(first, has(m, p), has(n, BUILT_BEFORE))
}
SPLIT <- r"-((?:CONVERT|SPLIT|DIVIDE)\b (?:THE |AN? |ONE |1 |REAR |FRONT |\d-STORY |DETACHED |ORDINANCE |EXISTING |STATE )*(?:ADU2?)(?: IN REAR OF LOT)? (?:TO|INTO) (?:TWO|2|\(?2\)?|\(2\)|TWO \(2\)) (?:DETACHED |ATTACHED |NEW |SEPARATE )*ADU)-"

# ---- An ADU in a new main building, parking, and a garage rebuilt into the ADU ----
# The words that say the ADU is attached or detached, wherever they sit around it
ANY_UNIT      <- r"-(\b(?:JADU|ADU2|ADU)\b)-"
ATTACHED_ADU  <- r"-(\bATTACHED (?:(?!GARAGE|CARPORT|DETACHED)[\w'"\-./()&,]+ ){0,8}?(?:JADU|ADU2|ADU)\b|(?:JADU|ADU2|ADU)\b[^.;]{0,40}?\bATTACHED\b(?! (?:GARAGE|\d|TWO|ONE|CARPORT|DECK|PATIO|TRELLIS|BALC|PORCH)))-"
DETACHED_ADU  <- r"-(\bDETACHED (?:[\w'"\-./()]+ ){0,5}?(?:JADU|ADU2|ADU)\b|(?:JADU|ADU2|ADU)\b[^.;]{0,25}?\bDETACHED\b)-"
# A main building is named, once buildings that are only there for context are set aside
CONTEXT_MAIN  <- r"-((?:EXISTING|REAR OF|BEHIND|FOR) (?:AN? |THE |EXISTING |ONE |2-STORY |1-STORY )*(?:SFD|DUPLEX|APARTMENT\w*|RESID\w*))-"
MAIN_NAMED    <- r"-(\b(?:SFD|DUPLEX(?!ES? \()|TRIPLEX|FOURPLEX|APART\w*|APTS?|MULTI\w*|MIXED|SB-?\s?9|DWELL\w*|DWG|DWLG|RESID\w*|HOUSE|HOMES?|TOWNHO\w*|CONDO\w*|LIVE|BUILDINGS?|BLDG|COMMERCIAL|RETAIL|STORY \d+|\d+[- ]?UNITS?|UNITS|FAMILY|SFR|MAIN)\b)-"
# Parking stalls converted into the ADU, and parking that only says where a room is
PARKING_TO_ADU <- r"-(CONVERT\b(?:(?!\b(?:TO|INTO)\b (?:AN? |\(?\d|NEW|ADU|JADU|ONE|TWO|MULT))[^.;]){0,150}?\b(?:PARKING|STALLS?|PKG|PRKG)\b[^.;]{0,110}?\b(?:TO|INTO|AS|FOR|CREATE)\b[^.;]{0,60}?(?:JADU|ADU2|ADU))-"
PARKING_PLACE  <- r"-(HORSE|\b(?:AT|OVER|ON|BELOW|ABOVE)\b[^.;,&]{0,30}?\(?\b(?:PARKING|PKG)\b)-"
# A garage taken down except for a wall or footing and rebuilt as the ADU; not when a garage stays or a house is rebuilt with it
GARAGE_REBUILT <- r"-(\b(?:DEMO\w*|REMOV\w*|REBUIL\w*|REPLAC\w*|RECONSTRUCT\w*)\b[^;]{0,90}?\b(?:GARAGE|CARPORT)\b[^;]{0,90}?\b(?:EXCEPT|ALL BUT|LEAVING|KEEP\w*|TO REMAIN)\b|\b(?:EXCEPT|ALL BUT|KEEP\w*|LEAVING)\b[^;]{0,60}?\b(?:WALLS?|LF|FOOTING|LINEAR)\b[^;]{0,60}?\bGARAGE\b|(?:MAJOR (?:REMODEL|ALTERATION)\w*|REMODEL)[^.;]{0,40}? TO (?:THE )?(?:EXISTING )?(?:DETACHED |ATTACHED |\d-CAR )*GARAGE[^.;]{0,30}? TO (?:MAKE|CREATE|BECOME)[^.;]{0,30}?(?:JADU|ADU2|ADU))-"
GARAGE_KEPT    <- r"-((?:NEW|REBUIL\w*|RECONSTRUCT\w*|REMAINING|\d-CAR|ONE CAR|TWO CAR|1 CAR|2 CAR)[^.;]{0,40}?GARAGE[^.;]{0,40}?(?:WITH|W/|AND|BELOW|UNDER|TO REMAIN)|ABOVEGAR|ABOVE|OVER (?:THE )?(?:EXISTING |NEW )*GARAGE|GARAGE TO REMAIN|\bSFD\b|DUPLEX|SB-?\s?9|(?:W/|WITH) ?(?:AN? |NEW )*ATTACHED (?:[\w-]+ ){0,2}GARAGE)-"
NEW_MAIN_DETAIL <- "Built with a new main building"
LATER_LEGAL     <- "A later permit calls it unpermitted"

# ---- Whole projects -----------------------------------------------------------
type_projects <- function(projects, permits, read_list) {
  p <- projects; id <- seq_len(nrow(p)); c0 <- permits; c0$i <- match(c0$proj, p$root); c0 <- c0[!is.na(c0$i), ]; c0$ord <- seq_len(nrow(c0))
  p$work_desc[is.na(p$work_desc)] <- ""; first_of <- function(d) d[!duplicated(d$i), ]
  reading <- function(d) cbind(d[c("i", "txt")], read_all(d$txt, d$ptype, d$use))

  # 1. The first ADU permit, then the original permits when it does not settle the kind
  o <- c0[c0$sup == 0, ]; o <- o[o$WORK_DESC != p$work_desc[o$i], ]
  base <- data.frame(i = id, txt = p$work_desc, ptype = p$permit_type, use = p$use_desc)
  cand <- rbind(base, data.frame(i = o$i, txt = o$WORK_DESC, ptype = p$permit_type[o$i], use = ifelse(is.na(o$USE_DESC), p$use_desc[o$i], o$USE_DESC)))
  r <- reading(cand); f <- first_of(r[r$kind != K_NOT, ]); res <- r[id, ]; res[f$i, ] <- f; res$txt[!id %in% f$i] <- p$work_desc[!id %in% f$i]
  res$src <- "first ADU permit"

  # 2. A later supplement that restates the whole scope replaces it (latest first)
  s <- c0[c0$sup > 0, ]; s <- s[order(s$i, -s$ord), ]; w <- s$WORK_DESC
  keep <- has(norm(w), UNIT) & has(w, RESTATE) & has(w, r"-((?i)DESC|SCOPE|TO READ|INSTEAD|CHANGE\w*\W+FROM|RECONSTRUCT)-")
  s <- s[keep, ]; w <- w[keep]
  to_new <- has(w, r"-((?i)CHANGE\W+(?:WORK\W+)?SCOPE\W+FROM.{3,60}TO NEW BUILDING)-")
  cut1 <- regexpr(r"---((?i)(DESC\w*|SCOPE|CHANG\w*)(?:(?!FROM).){0,40}\bFROM\b.{5,300}?["\s](?:IN)?TO:?\s*["“]?\s*(?=(\(N\)|NEW|CONV|ADD|DET|"|[\d(])))---", w, perl = TRUE)
  cut2 <- regexpr(r"-((?i)(DESC\w*|SCOPE)[^.]{0,25}?\b(TO|READ|INTO)\b\W+(?=.*(ADU|DWELL|UNIT)))-", w, perl = TRUE)
  from <- ifelse(cut1 > 0, cut1 + attr(cut1, "match.length"), ifelse(cut2 > 0, cut2 + attr(cut2, "match.length"), 1))
  wd <- substring(w, from); n <- norm(wd); rr <- read_all(wd, p$permit_type[s$i], p$use_desc[s$i])
  states <- has(n, paste0(r"-(CONVERT|(NEW|ADD|ADDITION|DETACHED|ATTACHED|PROPOSED)\b[^.;]{0,60})-", UNIT, "|", UNIT, "[^.;]{0,20} ADDITION")) &
    rr$kind != K_NOT & rr$rule %in% c("garage", "conv", "new", "above", "add")
  stops <- states & rr$rule == "new" & !has(n, r"-(\bNEW\b|DETACHED)-")
  a <- data.frame(i = s$i, txt = w, rr)
  a$kind[to_new] <- K_NEW; a$rule[to_new] <- "new"; a$detail[to_new] <- ""
  a$stop <- stops & !to_new; a <- first_of(a[to_new | states, ]); a <- a[!a$stop, ]
  res$src[a$i[a$txt != res$txt[a$i]]] <- "later supplement"
  res[a$i, c("txt", "kind", "detail", "rule")] <- a[c("txt", "kind", "detail", "rule")]

  # 3. A permit numbered as a new building but filed as another type is read as new, when nothing existing is named
  i <- which(substr(p$root, 3, 5) == "010" & !endsWith(p$permit_type, "New") & res$rule %in% c("none", "altint", "add", "altnew", "add?"))
  i <- i[!has(norm(res$txt[i]), r"-(\bEXISTING (?!GRADE)|CONVERT)-")]
  if (length(i)) res[i, c("kind", "detail", "rule")] <- read_all(res$txt[i], rep("Bldg-New", length(i)), p$use_desc[i])

  # 4. Still not stated: the latest supplement that states a kind
  s <- c0[c0$sup > 0 & c0$i %in% which(res$kind == K_NOT), ]; s <- s[order(s$i, -s$ord), ]
  if (nrow(s)) {
    r <- reading(data.frame(i = s$i, txt = s$WORK_DESC, ptype = p$permit_type[s$i], use = p$use_desc[s$i]))
    r <- first_of(r[r$kind != K_NOT, ]); res[r$i, c("txt", "kind", "detail", "rule")] <- r[c("txt", "kind", "detail", "rule")]; res$src[r$i] <- "later supplement"
  }

  # All descriptions of the project together: junior ADU, prefabricated, legalizing
  u <- c0[!duplicated(paste(c0$i, c0$WORK_DESC, sep = "\r")), ]
  all_txt <- unname(vapply(split(u$WORK_DESC, factor(u$i, levels = id)), paste, "", collapse = " . ")); na <- norm(all_txt); nu <- norm(res$txt)
  jnew <- has(na, r"-(\bJADU\b)-") & !has(na, "EXISTING JADU") & !has(na, "SFD (?:W|W/|WITH) JADU")
  j <- p$jadu_max > 0 | p$use_desc %in% "Junior Accessory Dwelling Unit" | jnew
  both <- j & ((p$adu_max > 0 & p$jadu_max > 0) | (has(swap(na, r"-(NO ADU|ADU (?:STANDARD|SECTION))-", ""), r"-((?<!OR )\bADU2?\b)-") & has(na, r"-(\bJADU\b)-") & p$units > 1))
  out <- data.frame(root = p$root, res[c("kind", "detail", "rule")], unit = ifelse(both, "ADU and JADU", ifelse(j, "JADU", "ADU")),
                    prefab = ifelse(has(all_txt, PREFAB), "Yes", "Not stated"),
                    added_area = res$kind %in% c(K_GARAGE, K_INSIDE, K_OTHER) & (endsWith(p$permit_type, "Addition") | has(nu, r"-(\bADDITION\b|\bADD\b)-")),
                    source = res$src, basis = "rules", made_from = "", row.names = NULL)

  # 5. Rules that follow from the review of the not stated projects
  set <- function(i, k, r, d = NULL) { out$kind[i] <<- k; out$rule[i] <<- r; if (!is.null(d)) out$detail[i] <<- d }
  i <- which(out$kind == K_NOT & out$rule == "conv?" & !has(nu, r"-(\bUDU\b|EXISTING ADU|UNPERMITTED)-"))
  gar <- has(drop_context(nu[i]), r"-(\bGARAGE\b|\bCARPORT\b|DEMOGAR)-"); set(i[gar], K_GARAGE, "garage, loose wording"); set(i[!gar], K_OTHER, "unnamed space")
  set(which(has(nu, SPLIT)), K_NEW, "split", "Existing ADU split into two")
  set(which(has(nu, YARD_SPACE)), K_NEW, "open space")
  i <- which(out$kind == K_OTHER & out$rule != "whole"); k <- second_look(nu[i], p$sub_type[i]); set(i[k != K_OTHER], k[k != K_OTHER], "second look")
  set(which(has(nu, ADD_TO_EXISTING) & !has(na, MAKES_UNIT)), K_NOT, "addition to an ADU", "Addition to an ADU that already existed")
  set(which(has(all_txt, VOID_ONLY)), K_NOT, "void", "")
  legal <- is_legalizing(na)
  out$cites_law <- has(toupper(all_txt), LEGALIZE_LAW) & !legal

  # 5b. Rules that follow from the author's check of 100 projects
  # A permit covers one building, so an ADU on the permit for a new house, duplex or apartment building is attached to it, unless the
  # permit says detached or cites a detached code section. When the permit names only an ADU, the ADU is the new building.
  att <- has(nu, ATTACHED_ADU); det <- has(nu, DETACHED_ADU); code <- code_loc(nu)
  built <- out$kind == K_NEW & out$detail == NEW_MAIN_DETAIL & !legal
  solo <- built & !att & has(nu, ANY_UNIT) & !has(swap(nu, CONTEXT_MAIN, " "), MAIN_NAMED)
  set(which(solo), K_NEW, "names only an ADU", "")
  one_bldg <- built & !solo & !has(nu, "ATTACHED TO EACH OTHER")
  set(which(one_bldg & att), K_ADD, "new main building, says attached")
  set(which(one_bldg & !att & !det & code >= 0), K_ADD, "new main building, one building on the permit")
  set(which(out$kind %in% c(K_INSIDE, K_OTHER) & !legal & has(nu, PARKING_TO_ADU) & !has(nu, PARKING_PLACE)), K_GARAGE, "parking")
  set(which(out$kind %in% c(K_NEW, K_ADD) & out$detail != NEW_MAIN_DETAIL & !legal & !endsWith(p$permit_type, "New") & has(nu, GARAGE_REBUILT) & !has(nu, GARAGE_KEPT)),
      K_GARAGE, "garage rebuilt", "")
  # Legalizing is judged by the original permit when that permit already creates the ADU
  o <- c0[c0$sup == 0 & c0$i %in% which(legal), ]; o <- o[!duplicated(paste(o$i, o$WORK_DESC, sep = "\r")), ]
  o_txt <- vapply(split(o$WORK_DESC, factor(o$i, levels = id)), paste, "", collapse = " . "); no <- norm(unname(o_txt))
  later <- legal & has(no, ANY_UNIT) & !is_legalizing(no); legal[later] <- FALSE

  # 6. Projects settled by reading them
  h <- read_list[read_list$project_root %in% out$root, ]; i <- match(h$project_root, out$root); k <- h$kind != ""
  same <- h$kind == out$kind[i]
  out$detail[i[k]] <- ifelse(h$detail[k] == "none", "", ifelse(h$detail[k] != "", h$detail[k], ifelse(same[k], out$detail[i[k]], ""))); out$kind[i[k]] <- h$kind[k]; out$rule[i[k]] <- "read"
  out$basis[i] <- h$basis; legal[i[h$legalizing == "yes"]] <- TRUE; legal[i[h$legalizing == "no"]] <- FALSE

  k <- later & !out$root %in% read_list$project_root; out$detail[k] <- LATER_LEGAL; out$rule[k] <- "original permit"

  # 7. Legalizing an unpermitted unit comes before the other kinds; the space it was made from is kept
  i <- which(legal & out$kind != K_NOTADU); out$made_from[i] <- out$kind[i]; out$kind[i] <- K_LEGAL
  out
}
