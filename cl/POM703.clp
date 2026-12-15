7302 H            Y
     F****************************************************************
     F*
     F*--------------------------------------------------------------*
     F* DATE: APRIL   17, 1991    AUTHOR:  *REDACTED*                *
     F*--------------------------------------------------------------*
     F*  This program is a stripped clone of POM503                  *
     F*--------------------------------------------------------------*
     F*                                                              *
     F* THIS PROGRAM DOES THE FOLLOWING:                             *
     F*                                                              *
     F* PURCHASE ORDER REVISION 4 CORRECTING RECEIVING DOCUMENTS     *
     F*                                                              *
     F*****************************************************************
     F* PROGRAM MODIFICATIONS LOG                                     *
     F*****************************************************************
     F* ..DATE..  ..PROGRAMMER..  FLAG   ........DESCRIPTION......... *
A-LXLF*  8/09/91  Linda Lin       A-LXL Fix following problems        *
A-LXLF*                                 1. Invalid Msg if sts=8 chg   *
A-LXLF*           PJ# 91-0234              into "Invalid Status Code" *
A-LXLF*           From SPD              2. After CMD3 accept & reopen *
A-LXLF*                                    again price were last reg  *
A-LXLF*                                    retail.                    *
A-LXLF*                                 3. Change to allow ship date  *
A-LXLF*                                    to be earlier than current *
A-LXLF*                                    date.                      *
A-LXLF*  8/15/91  Linda Lin       A-LXL 4. Change to allow cancel date*
A-LXLF*                                    to be earlier than current *
A-LXLF*                                    date.                      *
     F*  8/23/91  *REDACTED*             1. Allow entry of upcvend for *
     F*                                    new lines.                 *
     F*                                 2. Get next price for new line*
     F* 12/05/91  J.R. LLOYD            1. Fix line# on global upc add*
     F*                                                               *
A-KL1F*  1/06/92  K. LEEMAN             1. Allow discontinued items   *
     F*                                    to be changed.             *
     F*                                 2. Z-add Pomqty to Pomorg when*
     F*                                    writing new recs to Pomdtl *
     F*                                 3. Calculate new original qty *
     F*                                    if updating recs in Pomdtl *
     F*                                 4. Allow global change to the *
     F*                                    fld Posdat in Pomhdr after *
     F*                                    today's date. Recalculate  *
     F*                                    cancel date after change.  *
     F*                                 5. Allow selection of records *
     F*                                    with field Postat that is  *
     F*                                    equal Option # 6069 only   *
     F*                                    for processing.            *
     F* TBK 04/07/92 - EDIT UPC ALLOW ONLY TYPE N                    *
     F* TBK 04/23/92 - ALLOW RELOCATED CLOSED STORES TO BE REVISED   *
A-KL2F*  7/30/92  K. LEEMAN             1. Do not check dept of UPC#  *
     F*                                    already on PO.             *
     F*  3/22/93  J.R. LLOYD            1. Prevent Special Order P.O. *
     F*                                    revision.                  *
     F*  4/26/93  J.R. LLOYD            1. Allow for P.O. with over   *
     F*                                    25 pages.                  *
     F*  5/03/93  J.R.LLOYD             1. Verify that Ship-Date is   *
     F*                                    < 1 year in future.        *
     F*  6/04/93  *REDACTED*             1. Allow global event code chg*
     F*  5/16/94  *REDACTED*             1. WRITE POM700W TO PRINT REV.*
     F*                                    DOCUMENT FOR STORE         *
     F*  8/02/94  J.R. LLOYD            1. Allow Global change when   *
     F*                                    1st store is closed.       *
     F*                                 2. Omit closed store and      *
     F*                                    closed/cancelled Str/PO    *
     F*                                    from store selection.      *
     F*                                 3. Allow Global 'E'vent change*
     F*                                    regardless of the above.   *
     F*  4549    TBK  DO NOT ALLOW REVISION ON EDI ORDER NOT SENT     *
     F*  4555    AXY  DO NOT ALLOW REVISION ON P.O. HAD BEEN RECEIVED *
     F*  4696    AXY  BLINKING P.O.# IF P.O. HAD BEEN SUSPEND         *
     F*  4696    RDC  SEND MSG IF NO RCDS FOR ZERO OUT UPC            *
     F*  7302    LXL  YEAR 2000                                       *
     F*                                                               *
     F*  7127  07/07/98   AXG  Y2K POST-CONVERSION FIX,               *
     F*                        REMOVE REFS TO UDATE FROM PGM.         *
     F*  7700  07/28/98   RXR  FIX REPEAT OF POCDAT ON MULTI PO       *
     F*                        REVISIONS.                             *
     F*  7709  07/30/98   PXB  UPDATE POMHST RECORD WHEN CHANGE MADE  *
     F*                        TO SHIP AND CANCEL DATES
     F*  7815  09/02/98   PXP  COMMENT OUT LINE WHICH WAS PUTTING     *
     F*                        ZEROS IN SHIP DATE FILED OF POMHST WHEN*
     F*                        TRYING TO CHANGE THE CANCEL DATE       *
     F*  8032  11/06/1998 KXS  SYNC POMHDR TO POMHST ON EVENT1 AND    *
     F*                        EVENT2
     F*  8511  04/05/99   JXB  PRE-POST DISTRO ZERO UPC QTY IN POMDSQ *
     F*                   JXB  SQL, AND IF PO IS IN RECEIVED STATUS
     F*                   JXB  NO CHANGES ARE ALLOWED.
     F*  9095  08/25/99   JXB  INCREASE FIELD SIZE TO AVOID           *
     F*                   JXB  TRUNCATION. Y2K                        *
     F*  9084  08/30/99   JXB  INCREASE BUYQTY FIELD 2 MORE BYTES     *
     F*  9084  08/30/99   JXB  INCREASE BUYQTY FIELD 2 MORE BYTES     *
     F*  9758  01/21/2000 JXB  ZERO OUT UPC ON A PO CHANGE            *
     F* 10012  03/10/2000 LXS  ADD CHECK FOR QTY WHEN CHAIN TO INVUPC *
     F* 10901  08/22/2000 AXT  SEARCH BY SKU IF UPC IS NOT EXISTING   *
     F*                        TO AVOID DUPLICATE RECORD FOR SKU      *
     F* 10821  09/25/2000 AXT  ADD F4 TO SELECT ALL STORES            *
     F* GXF_000004 11/01/01    Check HTS Code for Canadian POs
     F*        02/05/2001 AXT  Remove validation of ASNUM in SR EDIT.
     F*                        Because the UPC is already validated if
     F*                        it belongs to the same UPC vendor.
     F*                        Check dept if adding new item.
     F* AXT16  02/16/2001 AXT  Get cost from alternate vendor if SKU
     F*                        has an alternate vendor.
     F*
     F* RXB   03/08/2001       Default SNDFLG to 'Y'
     F*
     F* AXT18  04/18/2001 AXT  Check ASN if existing when zeroinf out
     F*                        quantity.
     F*
     F* AXT07  05/07/2001 AXT  Fix bug when zeroing out UPC. The subfile
     F*                        field DSVND should not be overlaid
     F* JXJ01  05/11/2001 JXJ  MODIFIED TO STORE ORIGINAL PO QTY COST  e
     F*                        AND RETAIL IN POMHST.
     F* AXT100101 11/08/01 GXF Add additional logic to validate Ship
     F*                        Date when POTYPE = 'I'.  If Ship Date
     F*                        has been changed, update POIMPPF
AXT10F*           02/13/02 AXT Validate LNCOST <> 0
     F* DXM    12/17/2001      Do not allow User to change Ship Date
     F*                        later than this period. If so, Superivor
     F*                        with password RELEASE can override.
     F* PROJ   DXM121701
     F* JXJ    03/06/2002      FIXED 0 SHIP DATE PROBLEM
AXT26F* AXT    03/08/02        EXCLUDE SKU FROM IMPORT IF QTY = 0
     F*
     F* JXF    2002/03/26      STORE NUMBER EXPANSION
IMPRTF* AXT    2002/04/24      RECALCULATE IMPORT TOTAL CM WHEN PO REVISED
AXT11F* AXT    2002/09/11      ALLOW AUTHORIZE USERS TO BY PASS FOB DATE
     F*                        CHANGE WHEN CHANGING SHIP DATE (THIS IS
     F*                        ONLY WHEN THEY CHOOSE TO CHANGE SHIP DATE
     F*                        OPTION = 'D')
10102F* DXM 10102              BOMBS OUT INDEX OVER 300                SED
AXT31F* AXT    2002/11/02      Accept parameter from PO0075 and POM563
AXT21F* AXT    2002/11/21      Get first cost for import PO when adding
AXT21F*                        new SKU instead of landed cost.
10312F* DXM    2002/11/22      PREPARE WORK FILE (POEXCPTW) PO EXCPTION
10312F*        DXM10312
MXM   * MXM    2003/02/27      ADD POMCHG FILE                        *
      * JXJ    2003/04/11      USE SEPERATE OPTION# FOR NEW STORE     *
      *                        PO'S.                                  *
      * WXS    2003/05/02      FIX POMHST EVENT CODE UPDATE BUG       *
      * JXJ    2003/05/06      USE SEPERATE OPTION# FOR AD PO'S       *
      * WXS    2003/06/10  WXS030609A  ADD VENDOR TO POMHST KEY LIST  *
30728F* DXM    2003/07/28      ADD SCREEN SFDTA4 FOR CHANGING RETAIL  *
30728F*        DXM30728        COST BY SKU NUMBER FOR PO NUMBER       *
     F* JXJ    2003/09/21      ADD ERROR IF STATUS P WHEN CHECKING FOR*
     F*                        ACTIVE SKUS STATUS                     *
      ****************************************************************
      *                                                              *
      *   DATE MODIFIED.:  03/09/2004                                *
      *   S. R. NUMBER..:  WXS040309B                                *
      *   PROGRAMMER....:  *REDACTED*                                *
      *   DESCRIPTION...:  ENSURE THAT FOB DATE ALWAYS FALLS ON A    *
      *                    SUNDAY. IF INITIAL FOB DATE IS NOT SUNDAY *
      *                    USE PREVIOUS SUNDAY. FOR CANCEL DATE,     *
      *                    USE OPTION RECORD 1982.                   *
      *                                                              *
      *   DATE MODIFIED.:  03/23/2004                                *
      *   S. R. NUMBER..:  WXS040309B                                *
      *   PROGRAMMER....:  *REDACTED*                                *
      *   DESCRIPTION...:  FREEZE SHIP DATES OF AD ORDERS.           *
      *                                                              *
      *****************************************************************
 40308*   DATE MODIFIED.:  03/30/2004                                *
      *   S. R. NUMBER..:  DXM40308                                  *
      *   PROGRAMMER....:  *REDACTED*                                 *
      *   DESCRIPTION...:  PERMIT QUANTITY CHANGES FOR INDIVIDUAL    *
      *                    STORES                                    *
      *****************************************************************
      *   DATE MODIFIED.:  05/11/2004                                *
      *   S. R. NUMBER..:  JXJ051104                                 *
      *   PROGRAMMER....:  *REDACTED*                                *
      *   DESCRIPTION...:  CHANGED PASSWORD FOR AD SHIP DATE REVISION*
      *                    (OPTIONS RECORD 3031)                     *
      *****************************************************************
      *   DATE MODIFIED.:  06/08/2004                                *
      *   S. R. NUMBER..:  WXSBUGFIXS                                *
      *   PROGRAMMER....:  *REDACTED*                                 *
      *   DESCRIPTION...:  ONLY CLEAR PASSWORD IF *IN11 NOT PRESSED. *
      *****************************************************************
      *   DATE MODIFIED.:  07/14/2004                                *
      *   S. R. NUMBER..:  WXS040714A                                *
      *   PROGRAMMER....:  *REDACTED*                                 *
      *   DESCRIPTION...:  BYPASS PASSWORD FOR STATUS 2 AD ORDERS    *
      *****************************************************************
      *   DATE MODIFIED.:  10/25/2004                                *
      *   S. R. NUMBER..:  DXM102504                                 *
      *   PROGRAMMER....:  *REDACTED*                                  *
      *   DESCRIPTION...:  WHEN QUANTITIES CHANGED DID NOT UPDATE    *
      *                    POMORG.                                   *
      *****************************************************************
      *   DATE MODIFIED.:  04/05/2005                                *
      *   S. R. NUMBER..:  WXSBUGFIXS                                *
      *   PROGRAMMER....:  *REDACTED*                                 *
      *   DESCRIPTION...:  EXECUTE LEAD TIME SR BEFORE GETFOB TO GET *
      *                    OVERSEAS LEAD TIME.                       *
      *
      *   DATE MODIFIED.:  04/19/2005                                *
      *   S. R. NUMBER..:  SPOKE JDA                                 *
      *   PROGRAMMER....:  *REDACTED*                                 *
      *   DESCRIPTION...:  RECOMPILE ONLY TRFBATCH EXPANSION         *
      *                                                              |*
      *   DATE MODIFIED.: 2005-05-24                                 |*
      *   S. R. NUMBER..: BW050523B                                  |*
      *   CHANGED BY....: *REDACTED*                                     |*
      *   DESCRIPTION...: 1) ADDED FIELDS IN ASNDETPF                |*
      *                   2) RECOMPILE ONLY                          |*
      *                                                              |*
      *   DATE MODIFIED.: 2005-06-08                                 |*
      *   S. R. NUMBER..: RB060805                                   |*
      *   CHANGED BY....: *REDACTED*                                     |*
      *   DESCRIPTION...: MAKE ARRAY STR 550                         |*
      *****************************************************************
     FPOM703FMCF  E                    WORKSTN      KINFDS INFDS
     F                                        RRN   KSFILE SCRN2
     F                                        RRN1  KSFILE SFDTA1
     F                                        RRN2  KSFILE SFDTA2
     F                                        RRN3  KSFILE SFDTA3
30728F                                        RRN4  KSFILE SFDTA4
40308F                                        RRN5  KSFILE SFDTA5
40308F                                        RRN6  KSFILE SFDTA6
     FMENUCTL IF  E                    DISK                           UC
     FPOMHDR  UF  E           K        DISK
MXM  FPOMCHG  O   E                    DISK
     FPOMDTL  UF  E           K        DISK                      A
30728FPOMDTLLCIF  E           K        DISK
30728F            RPOMDTL                           KRENAMEPODTL
     FPOMDTLL9IF  E           K        DISK
     F            RPOMDTL                           KRENAMEINPDTL
10901FPOMDTLZ3UF  E           K        DISK                      A
10901F            RPOMDTL                           KRENAMESKUDTL
GXF10FPOMDTLZ0IF  E           K        DISK
|    F            RPOMDTL                           KRENAMEDTLZ0
|    FLNITEMP IF  E           K        DISK
|    FTBLFRCPFIF  E           K        DISK
GXF10FPOIMPPF UF  E           K        DISK
     FINVMST  IF  E           K        DISK
GXF  FINVMST2 IF  E           K        DISK
AXT16FINVVEN  IF  E           K        DISK
     FINVUPC  IF  E           K        DISK
     FINVDPT  IF  E           K        DISK
     FAPSUPP  IF  E           K        DISK
     FTBLSTR  IF  E           K        DISK
     FOPTIONS IF  E           K        DISK                           UC
     FINVCAL  IF  E           K        DISK
12171FINVCALL1IF  E           K        DISK
12171F            DATECL                            KRENAMERINVCL
     FINVUMR  IF  E           K        DISK
     FRELOC   IF  E           K        DISK
     FEDI539W IF  E           K        DISK
30728FPOMHST  UF  E           K        DISK                      A
30728F            RPOMHST                           KRENAMERHSTXXX
30609FPOMHSTL1UF  E           K        DISK                      A
     FEDI703WHUF  E           K        DISK                      A
     FEDI703WDUF  E           K        DISK                      A
     FPOM700WLUF  E           K        DISK                      A
     F*ASNDTLL8IF  E           K        DISK
8511 FWHSDFT  IF  E           K        DISK
8511 FPOMDSQ  IF  E           K        DISK
8511 FWHDORDA2IF  E           K        DISK
8511 FWHDORDH7IF  E           K        DISK
8511 FASNDETLBIF  E           K        DISK
10312FPOEXCPTWUF  E           K        DISK                      A
40309FTBLFRZPFIF  E           K        DISK
     F*
      *****************************************************************
GXF  E*                   ERR     1  30 60               ERROR MESSAGES
AXT18E*GXF10              ERR     1  33 60               ERROR MESSAGES
GXF10E*****               ERR     1  34 75               ERROR MESSAGES
30728E*****               ERR     1  36 60               ERROR MESSAGES
30728E                    ERR     1  50 60               ERROR MESSAGES
MXM  E*                   UPC       999 13 0
MXM  E                    UPC       999 15 0
MXM  E*                   PUPC       46 13 0
MXM  E                    PUPC       46 15 0
     E                    RTL        45  9 2
     E                    CST        45  7 2
9095 E**                  UNT        45  5 0
9095 E                    UNT        45  7 0
     E                    CNT        45  5 0
     E                    PAG        45  3 0
10102E*****               STR       300  4 0
  |  E*****               SDAT      300  8 0
RB06 E******              STR       500  4 0
RB06 E                    STR       550  4 0
RB06 E*******             SDAT      500  8 0
RB06 E                    SDAT      550  8 0
7302 E*                   SDAT      300  6 0
A-KL1E                    STAT       10  1
     E                    ERS        60  1               MESSAGE STRING
40714E                    OPN        10  1               OPEN STATUS
     E*
      *****************************************************************
     IRPOM700W
     I              POSTAT                          STA700
31031IREDI703D
31031I              POMCST                          EDICST
     IINFDS       DS
     I                                    B 378 3790SFLLOC
      *
     I            DS
     I                                        1  60 ERS
     I                                        1  60 MSS
     I*
     I            DS
MXM  I*                                       1  130DSUPC
MXM  I                                        1  150DSUPC
MXM  I*                                       2   70DSVND
MXM??I                                        2   90DSVND
MXM  I*                                       8  130UPCCDE
MXM  I                                       10  150UPCCDE
     I            DS
MXM  I*                                       1  130IUPC
MXM  I                                        1  150IUPC
MXM  I*                                       2   70XVND
MXM??I                                        2   90XVND
     I*           DS
     I*                                       1  130VNUPC
     I*                                       2   70VNDDS
     I*                                       8  130UPCDS
GXF  I            DS
MXM  I*                                       1  130UPC@@
MXM  I                                        1  150UPC@@
MXM  I*                                       2   70UPCVND
MXM??I                                        2   90UPCVND
MXM  I*                                       8  130SIUPC
MXM  I                                       10  150SIUPC
     I            DS
     I                                        1  11 ACCPT
     I                                        1   1 ACTYP
     I                                        2   80ACPO#
     I                                        9  110ACSTR
     I*
10312I            DS
  |  I                                        1   60YMNEW
  |  I                                        1   40DATCYR
  |  I                                        5   60DATPER
  |  I            DS
  |  I                                        1   60YMOLD
  |  I                                        1   40SAVCYR
10312I                                        5   60SAVPER
     I            DS
     I                                        1 100 DATA
     I                                        1  20 FDATA
     I                                        1   1 TYPE
     I                                        2   70PO#
     I                                        8  110STORE
     I            DS
     I                                        1  20 LDATA
STONEI                                        1   40BEGSTR
     I*
9095 I**SVPOM       DS                        650
MXM5 I*SVPOM       DS                        656
MXM5 ISVPOM       DS                        658
     I                                        1   30SVPAGE
     I                                        4   50SVLINE
MXM  I*                                       6  180SVUPC
MXM  I                                        6  200SVUPC
9095 I***                               *****19  230SVQTY
MXM5 I*                                      19  250SVQTY
MXM5 I                                       21  270SVQTY
9095 I***                               *****24  302SVPRC
MXM5 I*                                      26  342SVPRC
MXM5 I                                       28  362SVPRC
MXM  I*                                      35  412SVCMP
MXM  I                                       37  432SVCMP
MXM  I*                                      42  460SVSTPK
MXM  I                                       44  480SVSTPK
MXM  I*                                      47  49 SVBYUM
MXM  I                                       49  51 SVBYUM
MXM  I*                                      50  52 SVSLUM
MXM  I                                       52  54 SVSLUM
MXM  I*                                      53  625SVUMCV
MXM  I                                       55  645SVUMCV
9095 I***                               *****59  633SVCOST
MXM5 I*                                      63  713SVCOST
MXM5 I                                       65  733SVCOST
MXM  I*                                      72  86 SVNDP#
MXM  I                                       74  88 SVNDP#
MXM  I*                                      87 101 SVSTL#
MXM  I                                       89 103 SVSTL#
MXM  I*                                     102 116 SVCOLR
MXM  I                                      104 118 SVCOLR
MXM  I*                                     117 131 SVSIZE
MXM  I                                      119 133 SVSIZE
MXM  I*                                     132 1340SVSDPT
MXM  I                                      134 1360SVSDPT
MXM  I*                                     135 135 SVFUNC
MXM  I                                      137 137 SVFUNC
MXM  I*                                     136 165 SVSTYL
MXM  I                                      138 167 SVSTYL
MXM  I*                                     166 1710SVNUM
MXM  I                                      168 1730SVNUM
MXM  I*                                     172 186 SVDESC
MXM  I                                      174 188 SVDESC
MXM  I*                                     187 1900SVCLR
MXM  I                                      189 1920SVCLR
MXM  I*                                     191 1940SVSIZ
MXM  I                                      193 1960SVSIZ
MXM   *****************************************************************
MXM  I           SDS
MXM  I                                        1  10 PROGRM
MXM  I                                      244 253 WSID
MXM  I                                      254 263 POMDBY
MXM   *****************************************************************
GXF10 *
|    I           IDS
|    I                                        1   6 FIELD
|    I                                        1   30LEAD
|    I                                        4   6 LEADC
|    I           IDS
|    I                                        1   8 FOBDTE
|    I                                        1   4 FOBCY
|    I                                        5   6 FOBM
|    I                                        7   8 FOBD
|     *
|    I           IDS
|    I                                        1   80PMEDD
|    I                                        1   20MM1
|    I                                        3   40DD1
|    I                                        5   80CCYY1
|     *
|    I           IDS
|    I                                        1   80PMED
|    I                                        1   40CCYY2
|    I                                        5   60MM2
|    I                                        7   80DD2
|     *
|    I              'Ship Date should hav-C         FLD1
|    I              'e a lead time of'
|    I              'days.  FOB Ship Date-C         FLD2
GXF10I              ' is'
     C*****************************************************************
     C           *ENTRY    PLIST
     C                     PARM           POUSER
AXT31C                     PARM           SPOTYP
AXT31C                     PARM           SPONUM
AXT31C                     PARM           SPOSTR
     C*
     C           POPKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C                     KFLD           SPOPAG
     C*
     C           PSTKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C*
     C           PS2KEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           STORE
     C*
     C           SUBKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C*
     C           UPCKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C                     KFLD           UPC#
     C*
     C           UP2KEY    KLIST
     C                     KFLD           POTYPE
     C                     KFLD           PONUMB
     C                     KFLD           POLOC
     C                     KFLD           IUPC
     C*
     C           STRKEY    KLIST
     C                     KFLD           POTYPE
     C                     KFLD           PONUMB
     C                     KFLD           POSTOR
     C*
30610C           HSTKEY    KLIST
30610C                     KFLD           POVNUM
30610C                     KFLD           POTYPE
30610C                     KFLD           PONUMB
30610C                     KFLD           POSTOR
     C*
     C           LOCKEY    KLIST
     C                     KFLD           POTYPE
     C                     KFLD           PONUMB
     C                     KFLD           POLOC
     C*
     C           SAVKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C                     KFLD           SVUPC
     C*
     C           DTLKY     KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C                     KFLD           SPOPAG
     C*
     C           DTLKEY    KLIST
     C                     KFLD           SPOTYP
     C                     KFLD           SPONUM
     C                     KFLD           SPOSTR
     C                     KFLD           SPOPAG
     C                     KFLD           POLIN#
     C*
     C           UPCKY     KLIST
     C                     KFLD           UPCX
     C                     KFLD           NTYPE
     C*
     C           KEYDUP    KLIST
     C                     KFLD           POTYPE
     C                     KFLD           PONUMB
     C                     KFLD           POSTOR
     C**
     C           KEYDSQ    KLIST                           =POMDSQ
     C                     KFLD           POTYPE
     C                     KFLD           PONUMB
     C**
8511 C           ASNKY1    KLIST
8511 C                     KFLD           SPOTYP
8511 C                     KFLD           SPONUM
8511 C**
AXT18C           ASNKY2    KLIST
AXT18C                     KFLD           SPOTYP
AXT18C                     KFLD           SPONUM
AXT18C                     KFLD           WKSTOR
AXT18C                     KFLD           INUMBR
8511 C**
8511 C           WHDKY1    KLIST
8511 C                     KFLD           STRNUM
8511 C                     KFLD           SPOTYP
8511 C                     KFLD           SPONUM
     C*
10901C           SKUKEY    KLIST
10901C                     KFLD           SVSKU
10901C                     KFLD           SPOTYP
10901C                     KFLD           SPONUM
10901C                     KFLD           SPOSTR
     C*
AXT16C           VENKEY    KLIST
AXT16C                     KFLD           INUMBR
AXT16C                     KFLD           SVNDR#
     C*
GXF10C           KEYLNI    KLIST
|    C                     KFLD           KYSK#
|    C                     KFLD           KYCO#
|    C*
|    C           DTLZ0K    KLIST
|    C                     KFLD           KYVN#
|    C                     KFLD           KYPOT
|    C                     KFLD           KYPO#
|    C                     KFLD           KYST#
|    C*
|    C           KEYFR1    KLIST
|    C                     KFLD           KYDI1
|    C                     KFLD           KYFO1
|    C                     KFLD           KYCDT   80
|    C*
|    C           KEYFR2    KLIST
|    C                     KFLD           KYDI2
|    C                     KFLD           KYFO2
|    C*
|    C           POIMP     KLIST
|    C                     KFLD           KYVEND
|    C                     KFLD           KYTYPE
|    C                     KFLD           KYNUMB
|    C                     KFLD           KYLOC
GXF10C*
12171C           CALKEY    KLIST
  |  C                     KFLD           DATCYR
  |  C                     KFLD           DATPER
12171C*
10312C           EXCKEY    KLIST
  |  C                     KFLD           PODPT
  |  C                     KFLD           POTYPE
  |  C                     KFLD           PONUMB
  |  C                     KFLD           POSTOR
10312C*
30728C*
  |  C           POMKEY    KLIST
  |  C                     KFLD           SPOTYP
  |  C                     KFLD           SPONUM
  |  C*
  |  C           EDIKEY    KLIST
  |  C                     KFLD           SPOTYP
  |  C                     KFLD           SPONUM
  |  C                     KFLD           STORE
30728C                     KFLD           IUPC
     C*
40308C           SKUKY2    KLIST
  |  C                     KFLD           SPOTYP
  |  C                     KFLD           SPONUM
  |  C                     KFLD           SSKU#
40308C*
7487 C           *LIKE     DEFN *DATE     OTDATE
7487 C           *LIKE     DEFN *DATE     INDATE
     C           *LIKE     DEFN RRN       SAVRRN
     C           *LIKE     DEFN RRN       HLDRRN
     C           *LIKE     DEFN SPOPAG    HLDPAG
     C           *LIKE     DEFN POLIN#    HLDLIN
     C           *LIKE     DEFN PGUNTS    SVPGU
     C           *LIKE     DEFN PGRETL    SVPGR
     C           *LIKE     DEFN PGRETL    DIFFR
     C           *LIKE     DEFN POCOST    DIFFC
     C           *LIKE     DEFN PGUNTS    DIFFU
     C           *LIKE     DEFN POUNTS    SVPOU
     C           *LIKE     DEFN PORETL    SVPOR
     C           *LIKE     DEFN ISTYL#    SAVST#
     C           *LIKE     DEFN ISTYLE    SAVSTL
     C           *LIKE     DEFN INUMBR    SAVNUM
     C           *LIKE     DEFN POSDAT    SHPDAT
     C           *LIKE     DEFN POCDAT    CANDAT
7487 C**         *LIKE     DEFN UDATE     TODDAT
7487 C           *LIKE     DEFN *DATE     TODDAT
     C           *LIKE     DEFN IUPC      UPC#
     C           *LIKE     DEFN POSTOR    HLDSTR
AXT18C           *LIKE     DEFN POSTOR    WKSTOR
10901C           *LIKE     DEFN INUMBR    SVSKU
GXF10C           *LIKE     DEFN INUMBR    KYSK#
|    C           *LIKE     DEFN LNCO#     KYCO#
|    C           *LIKE     DEFN POVNUM    KYVN#
|    C           *LIKE     DEFN POTYPE    KYPOT
|    C           *LIKE     DEFN PONUMB    KYPO#
|    C           *LIKE     DEFN POLOC     KYST#
|    C           *LIKE     DEFN POVNUM    KYVEND
|    C           *LIKE     DEFN POTYPE    KYTYPE
|    C           *LIKE     DEFN PONUMB    KYNUMB
|    C           *LIKE     DEFN POLOC     KYLOC
|    C           *LIKE     DEFN LNDIM     KYDI1
|    C           *LIKE     DEFN LNFOB     KYFO1
|    C           *LIKE     DEFN LNDIM     KYDI2
GXF10C           *LIKE     DEFN LNFOB     KYFO2
12171C           *LIKE     DEFN ASALPH    PASWRD+ 1
40308C           *LIKE     DEFN PWSSHP    PASSTR
40309C           *LIKE     DEFN PWSSHP    PASSHP
  |  C           *LIKE     DEFN POSDAT    CALDTE
  |  C           *LIKE     DEFN POSDAT    CHKDTE
XXXX C           *LIKE     DEFN POSDAT    CHGDTE
12171C           *LIKE     DEFN POSDAT    SAVDTE
40309C           *LIKE     DEFN POCDAT    SACDTE
40309C           *LIKE     DEFN POEVEN    SAVEV1
40309C           *LIKE     DEFN POEVEN    SAVEV2
10312C           *LIKE     DEFN POSDAT    SAVPOS
30728C           *LIKE     DEFN INUMBR    SAVSKU
  |  C           *LIKE     DEFN IUPC      SAVUPC
  |  C           *LIKE     DEFN PGRETL    RETTOT           RETL POMHDR
  |  C           *LIKE     DEFN PGRETL    RETTLH           RETL POMHST
  |  C           *LIKE     DEFN PGRETL    CSTTOT           COST POMHDR
  |  C           *LIKE     DEFN PGRETL    CSTTLH           COST POMHST
  |  C           *LIKE     DEFN POMCST    OLDCST           BEFORE CHANG
  |  C           *LIKE     DEFN POUNTS    UNTTOT           UNTS POMHDR
  |  C           *LIKE     DEFN POUNTS    UNTTLH           UNTS POMHST
  |  C           *LIKE     DEFN RRN       SVRRN1
  |  C           *LIKE     DEFN RRN       SVRRN4
40308C           *LIKE     DEFN RRN       SVRRN5
  |  C           *LIKE     DEFN RRN       SVRRN6
40308C           *LIKE     DEFN X         S
30728C           *LIKE     DEFN X         U
50405C           *LIKE     DEFN SPOSTR    SPOHLD
10901C                     MOVE *BLANK    BYSKU   1
     C*
10312C                     MOVE 'N'       XFLAG
AXT18C                     MOVE *OFF      ASNFLG  1
     C                     MOVE 'N'       NTYPE   1
     C                     MOVE POUSER    USER
GXF10C                     MOVEL*BLANK    ERRFLG  1
GXF  C                     MOVEL*BLANK    UPDFLG  1
     C                     MOVE 'Y'       SNDFLG
     C                     Z-ADD26        SCRNSZ  30
     C                     Z-ADD0         UPC#
     C                     TIME           HMSMDY 140
     C                     MOVE HMSMDY    TODAY   80
7302 C                     Z-ADD*DATE     TODAY
MXM  C                     MOVE TODAY     POLCHG
MXM  C                     MOVELHMSMDY    POTIME
7302 C*                    MULT 10000.01  TODAY
     C*
     C                     OPEN MENUCTL
     C           1         CHAINMENUCTL              99
     C                     CLOSEMENUCTL
     C*
     C* GET SYSTEM VALUE FOR MAXIMUM ALLOW DIFFERENCE BETWEEN ENTERED
     C* PO AND CONTROL AMOUNT ENTERED.
     C                     OPEN OPTIONS
12171C           3022      CHAINOPTIONS              99
12171C  N99                MOVELCTLQAL    PASWRD
40309C**         3024      CHAINOPTIONS              99
JXJ5 C           3031      CHAINOPTIONS              99
40309C  N99                MOVELCTLQAL    PASSHP
40308C           3030      CHAINOPTIONS              99
40308C  N99                MOVELCTLQAL    PASSTR
     C           1331      CHAINOPTIONS              99
     C  N99                MOVE CTLQNV    DFTDIF  70
     C*
     C*  RETRIEVE # OF DAYS PAST SHIP DATE TO COMPUTE CANCEL DATE
     C*   FROM THE OPTIONS FILE
     C*
     C                     Z-ADD1955      CTLQS#
     C           CTLQS#    CHAINOPTIONS              99
     C                     MOVE CTLQNV    CNLDAY  60
JXJ  C*
JXJ  C*  RETRIEVE # OF DAYS PAST SHIP DATE TO COMPUTE CANCEL DATE
JXJ  C*   FROM THE OPTIONS FILE (NEW STORES)
JXJ  C*
JXJ  C                     Z-ADD1980      CTLQS#
JXJ  C           CTLQS#    CHAINOPTIONS              99
JXJ  C                     MOVE CTLQNV    CNLDYN  60
JXJ  C*
JXJ  C*  RETRIEVE # OF DAYS PAST SHIP DATE TO COMPUTE CANCEL DATE
JXJ  C*   FROM THE OPTIONS FILE (AD ORDERS)
JXJ  C*
JXJ  C                     Z-ADD1981      CTLQS#
JXJ  C           CTLQS#    CHAINOPTIONS              99
JXJ  C                     MOVE CTLQNV    CNLDYA  60
40309C*
40309C*  RETRIEVE # OF DAYS PAST SHIP DATE TO COMPUTE CANCEL DATE
40309C*   FROM THE OPTIONS FILE (IMPORT ORDERS)
40309C*
40309C                     Z-ADD1982      CTLQS#
40309C           CTLQS#    CHAINOPTIONS              99
40309C                     MOVE CTLQNV    CNLDYI  60
     C*
     C*  RETRIEVE THE STATUS(S) WHICH ARE ALLOWED TO BE REVISED
     C*     FROM THE OPTIONS FILE
     C*
     C                     Z-ADD6901      CTLQS#
     C           CTLQS#    CHAINOPTIONS              99
     C                     MOVEACTLQAL    STAT
     C*
     C*
     C*  RETRIEVE THE # OF THE DAY OF THE WEEK WHICH IS SUNDAY
     C*     FROM THE OPTIONS FILE
     C*
     C                     Z-ADD0024      CTLQS#
     C           CTLQS#    CHAINOPTIONS              99
     C                     MOVE CTLQNV    DAYSUN  10
     C*
     C*  COMPUTE THE NUMBER OF THE DAY OF THE WEEK WHICH IS SATURDAY
     C*
     C           DAYSUN    SUB  1         DAYSAT  10
B001 C           DAYSAT    IFEQ 0
     C                     Z-ADD7         DAYSAT
E001 C                     END
     C*
40714C           1302      CHAINOPTIONS              99
40714C                     MOVEACTLQAL    OPN
     C*
     C                     CLOSEOPTIONS
     C*
     C*   INITIALIZE THE ACCEPT ARRAY FOR SPREAD P.O.'S
     C*
     C           SCR1      TAG
40308C                     MOVE 'Y'       SNDFLG
     C                     EXFMTSCRN1
30728C                     MOVE *BLANKS   ERROR
     C                     MOVEA'00000000'*IN,20
     C                     MOVEA'0000'    *IN,29
40309C                     MOVEA'00'      *IN,63
     C                     SETOF                     15
     C                     MOVE *BLANKS   MSG
8511 C                     MOVEA'000'     *IN,94
     C           *INKK     IFEQ *OFF
40309C                     MOVE *BLANKS   PWSSHP
     C                     ENDIF
     C*
     C   KA                GOTO END
     C*
     C* STORE SEARCH
     C*
B001 C   KC                DO
     C                     CALL 'TBL009'
     C                     PARM           SPOSTR
     C           SPOSTR    CHAINTBLSTR               99
     C                     GOTO SCR1
E001 C                     END
     C*
     C* P.O. SEARCH
     C*
B001 C   KE                DO
     C                     CALL 'POM577'
     C                     PARM           SPOTYP
     C                     PARM           SPONUM
     C                     PARM           SPOSTR
     C           SPOSTR    CHAINTBLSTR               99
     C                     GOTO SCR1
E001 C                     END
     C*
B001 C   KG                DO
     C                     CALL 'POM777'
     C                     PARM           SPOTYP
     C                     PARM           SPONUM
     C                     Z-ADD0         SPOSTR
     C                     MOVE *BLANKS   STRNAM
     C                     GOTO SCR1
E001 C                     END
     C**  CHECK FOR PO THAT HAS BEEN PROCESSED AND AT THE DOOR OF WHSE
8511 C           ASNKY1    CHAINPOMDSQ               99
40308C*
  |  C           ZORA      IFEQ 'U'
  |  C           *IN99     ANDEQ*OFF
  |  C                     MOVELERR,37    MSG
  |  C                     GOTO SCR1
  |  C                     ENDIF
40308C*
8511 C           *IN99     IFEQ *OFF
8511 C           SPONUM    ANDNE*ZEROS
40308C*******    *INKK     ANDEQ*OFF
8511 C                     EXSR SRDOOR
8511 C**
8511 C** PO IN ASN SYSTEM
8511 C                     SELEC
8511 C           *IN96     WHEQ *ON
8511 C                     WRITESCRN1
8511 C                     EXFMTW70302
 |   C**
 |   C** PO IS BEING RECEIVED
 |   C**
 |   C           *IN95     WHEQ *ON
8511 C                     WRITESCRN1
8511 C                     EXFMTW70303
     C** PO HAS BEEN RECEIVED
 |   C**
 |   C           *IN94     WHEQ *ON
 |   C                     WRITESCRN1
 |   C                     EXFMTW70304
8511 C                     ENDSL
 |   C**
8511 C           *INKL     CABEQ*ON       SCR1
     C                     ENDIF
     C**
     C* ROLLUP
B001 C   88                DO
     C                     SETOF                     55
     C           PSTKEY    SETGTPOMHDR
     C                     READ POMHDR                   55
     C   55      *LOVAL    SETLLPOMHDR
     C   55                READ POMHDR                   55
     C                     EXCPTRELHDR
     C                     EXSR MOVFLD
     C                     GOTO SCR1
E001 C                     END
     C* ROLLDOWN
B001 C   89                DO
     C                     SETOF                     55
     C           PSTKEY    SETLLPOMHDR
     C                     READPPOMHDR                   55
     C   55      *HIVAL    SETGTPOMHDR
     C   55                READPPOMHDR                   55
     C                     EXCPTRELHDR
     C                     EXSR MOVFLD
     C                     GOTO SCR1
E001 C                     END
     C*
     C*  PO NUMBER CANNOT BE ZEROS
     C*
B001 C           SPONUM    IFEQ *ZEROS
     C                     SETON                     20
     C                     MOVELERR,1     MSG
     C                     GOTO SCR1
E001 C                     END
     C*
     C*  VALIDATE POTYPE
     C                     MOVE *BLANKS   TBLVAL
     C                     MOVEL'POTYPE'  TBLNAM            INSERT
     C                     MOVELSPOTYP    TBLVAL            VALUES
     C                     CALL 'TBLF04'                    SEE IF
     C                     PARM           TBLNAM  6          VALUE IS
     C                     PARM           TBLVAL  6          GOOD
     C                     PARM           TBLDSC 35
     C                     PARM           TBGOOD  1
B001 C           TBGOOD    IFNE 'Y'
     C                     SETON                     21
     C                     MOVELERR,2     MSG
     C                     GOTO SCR1
E001 C                     END
     C*
B001 C           SNDFLG    IFEQ 'Y'
     C           *INKK     CABEQ'1'       ENDSR1
E001 C                     END
     C*
     C                     MOVE POUSER    HDUSER 10
     C           PSTKEY    CHAINEDI703WH             90
B001 C           *IN90     IFEQ '0'
B002 C           SNDFLG    IFEQ 'Y'
     C                     MOVEAERR,25    ERS
     C                     MOVEAPOUSER    ERS,35
     C                     MOVELMSS       MSG
X002 C                     ELSE
     C                     MOVEAERR,26    ERS
     C                     MOVEAPOUSER    ERS,35
     C                     MOVELMSS       MSG
E002 C                     END
     C                     MOVE HDUSER    POUSER
     C                     SETON                     2021
     C                     GOTO SCR1
E001 C                     END
     C*
     C           ENDSR1    TAG
     C*
B001 C           ZORA      IFEQ ' '
     C*
     C* MUST ENTER A STORE# OR A GROUP SELECTION CODE
     C*
B002 C           SPOSTR    IFEQ 0
     C                     MOVELERR,19    MSG
     C                     SETON                     2224
     C                     GOTO SCR1
E002 C                     END
     C*
     C* STORE NUMBER MUST BE VALID
     C*
     C           SPOSTR    CHAINTBLSTR               99
B002 C           *IN99     IFEQ '0'
     C*
7302 C                     MULT 10000.0001STEDAT
7302 C*                    MULT 10000.01  STEDAT
B003 C           STEDAT    IFNE *ZEROS
     C           STEDAT    ANDLETODAY
      * CHECK IF STORE RELOCATED,  IF YES (99 OFF) NOT ERROR
STONEC*
STONEC***CHANGED RELOC TO 4 DIGIT STORE - 2002/03/26*******
STONEC                     Z-ADDSPOSTR    STR40   40
     C           STR40     CHAINRELOC                99    WAS SPOSTR
E003 C                     END
E002 C                     END
B002 C   99                DO
     C                     MOVELERR,4     MSG
     C                     SETON                     22
     C                     GOTO SCR1
E002 C                     END
     C*
     C*  PO MUST BE ON FILE
     C           PSTKEY    CHAINPOMHDR               99
B002 C           *IN99     IFEQ '1'
     C                     MOVELERR,3     MSG
     C                     SETON                     2021
     C                     GOTO SCR1
     C*                    ELSE
     C*          SUBKEY    CHAINASNDTLL8             59
     C*          *IN59     IFEQ '0'
     C*                    MOVE ERR,29    MSG
     C*                    SETON                     2021
     C*                    GOTO SCR1
X002 C                     ELSE
     C           POSTAT    LOKUPSTAT                     77STATUS
B003 C           *IN77     IFEQ '0'
     C                     MOVELERR,21    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
X003 C                     ELSE
B004 C           POEVEN    IFEQ '001'
     C                     MOVELERR,22    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
X004 C                     ELSE
     C           PSTKEY    CHAINEDI539W              99
B005 C           *IN99     IFEQ *OFF                       PO TO BE TRANSMITTED
     C                     MOVELERR,28    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
X005 C                     ELSE
     C                     EXCPTRELHDR
     C*
     C*  VALIDATE THAT THERE IS NO BATCH PROCESSING RUNNING AT THE
     C*    CURRENT TIME FOR THAT P.O.
     C*
E005 C                     END                             EDI539W EXIST
     C*                    END                             ASNDTL  EXIST
E004 C                     END                             POEVEN = '001'
E003 C                     END                             *IN77 EQ '0'
E002 C                     END                             *IN99 EQ '1'
     C*-------------------------------------------------------
B002 C           POSTAT    IFEQ '2'
     C                     MOVE 'N'       SNDFLG
E002 C                     END
     C*-------------------------------------------------------
     C*
     C                     Z-ADD0         SPOPAG
     C                     EXSR NEWOPT
     C                     MOVEA'00000000'*IN,20
     C                     MOVEA'0000'    *IN,29
40309C                     MOVEA'00'      *IN,63
12171C                     MOVEA'000'     *IN,46
12171C                     Z-ADDPOSDAT    SAVDTE
40309C                     Z-ADDPOCDAT    SACDTE
40309C                     MOVELPOEVEN    SAVEV1
40309C                     MOVELPOEVN2    SAVEV2
     C                     MOVE *BLANKS   ERROR
     C*
     C           START     TAG
     C                     WRITESCRN4
     C                     EXFMTSCRN3                      SUBFILE
     C                     MOVEA'00000000'*IN,20
GXF10C                     MOVEA'000'     *IN,29
GXF10C***                  MOVEA'0000'    *IN,29
40309C                     MOVEA'00'      *IN,63
     C                     MOVE *BLANKS   ERROR
GXF10C                     MOVE *OFF      *IN45
     C*
     C                     SETOF                     17
     C*
     C*-------------------------------------------------------
     C* CMD 1 = EXIT, RETURN BACK TO 1ST SCREEN
B002 C   KA                DO
     C*
     C*  CHECK TO SEE IF ANY CHANGES WERE MADE
     C*    FIRST CHECK TO SEE IF ANY MORE STORES WERE SELECTED
     C*
B003 C           *IN33     IFEQ '0'
     C                     MOVELERR,5     ERROR     P
     C                     SETON                     33
     C                     GOTO START
E003 C                     END
     C*
     C* IF NO CHANGES AND VALIDATION PASSED, ALLOW EXIT
     C*
     C                     SETOF                     33
RXB  C                     MOVE 'Y'       SNDFLG
     C                     GOTO SCR1
E002 C                     END
     C*
     C                     SETOF                     5253
     C*
     C*-------------------------------------------------------
     C*  CMD 04 = TOGGLE BETWEEN RETAIL AND COST
     C*      *IN18  -  '0' = RETAIL
     C*                '1' = COST
     C*
B002 C   KD                DO
     C*
B003 C           *IN18     IFEQ '0'
     C                     SETON                     18
X003 C                     ELSE
     C                     SETOF                     18
E003 C                     END
     C*
B003 C           1         DO   SAVRRN    X       30
     C           X         CHAINSCRN2                99
B004 C           *IN18     IFEQ '0'
B005 C           DOLLAR    IFNE 0
     C                     Z-ADDDOLLAR    COST
E005 C                     END
     C                     Z-ADDSAVRTL    DOLLAR
X004 C                     ELSE
     C                     Z-ADDCOST      DOLLAR
E004 C                     END
     C*
     C                     SETOF                     32
B004 C           EXSTFL    IFEQ 'Y'
     C                     SETON                     37
X004 C                     ELSE
     C                     SETOF                     37
E004 C                     END
     C                     UPDATSCRN2
E003 C                     END                             DO SAVRRN
     C                     GOTO START
E002 C                     END                             KD DO
     C*
     C*----------------------------------------------------------------
     C*
     C                     Z-ADDSFLLOC    SFSTRT
     C                     Z-ADDSFLLOC    SVSTRT  50
     C*
     C* PROCESS DETAIL RECORDS - FIND OUT IF ANY WERE SELECTED
     C* IND 52 IS ERROR INDICATOR
     C*
     C                     EXSR EDIT
     C*
     C   52                GOTO START
     C*-------------------------------------------------------
     C* CMD 07 = NEXT PAGE
     C*
B002 C   KG                DO
     C*
     C*  LOAD THE SUBFILE WITH THE NEXT PAGE
     C*    MAKE SURE THE CURRENT PAGE HAS DATA OR THEY CANNOT GO TO
     C*    THE NEXT PAGE
     C*
     C                     Z-ADD1         X
     C           *ZEROS    LOKUPPUPC,X                   99
B003 C           *IN99     IFEQ '1'
     C           X         ANDEQ1
     C                     MOVELERR,10    ERROR     P
     C                     GOTO START
E003 C                     END
     C*
     C*
     C                     EXSR SAVPAG
     C                     EXSR NEWPAG
     C                     EXSR LDFILE
     C                     Z-ADDSVPGC     PGCOST
     C                     Z-ADDSVPOC     TOTCST
     C                     GOTO START
E002 C                     END
     C*-------------------------------------------------------
     C* CMD 05 = PRIOR PAGE
     C*
B002 C   KE                DO
     C*
B003 C           SPOPAG    IFEQ 1
     C                     MOVELERR,13    ERROR     P
     C                     GOTO START
E003 C                     END
     C*
     C*  LOAD THE SUBFILE WITH THE PRIOR PAGE
     C*
     C                     EXSR SAVPAG
     C*
     C*   SUBTRACT THE CURRENT PAGE AMOUNTS FROM THE P.O. TOTALS
     C*     SO THEY DON'T GET ADDED IN MORE THAN ONCE
     C*
     C                     SUB  UNT,SPOPAGSVPOU
     C                     SUB  RTL,SPOPAGSVPOR
     C                     SUB  CST,SPOPAGSVPOC
     C                     SUB  CNT,SPOPAGSVPOCN
     C*
     C*   SUBTRACT THE PRIOR PAGE AMOUNTS FROM THE P.O. TOTALS
     C*     SO THEY DON'T GET ADDED IN MORE THAN ONCE
     C*
     C           SPOPAG    SUB  1         PRIPAG  30
     C                     SUB  UNT,PRIPAGSVPOU
     C                     SUB  RTL,PRIPAGSVPOR
     C                     SUB  CST,PRIPAGSVPOC
     C                     SUB  CNT,PRIPAGSVPOCN
     C*
     C                     Z-ADDSVPOU     TOTUNT
     C                     Z-ADDSVPOR     TOTRET
     C                     Z-ADDSVPOC     TOTCST
     C                     Z-ADDSVPOCN    TOTCNT
     C*
     C                     EXSR NEWPAG
     C                     EXSR LDFILE
     C                     Z-ADDSVPGC     PGCOST
     C                     Z-ADDSVPOC     TOTCST
     C                     GOTO START
E002 C                     END
12171C*
  |  C*-------------------------------------------------------
  |  C* DISPLACE SHIP DATE OVERRIDE WINDOW
  |  C*
  |  C   KH 46             DO
  |  C                     EXSR OVRDTE
  |  C  N47                GOTO START
  |  C                     ENDDO
12171C*
     C*
     C*-------------------------------------------------------
     C* ACCEPT DATA AND WRITE HEADER & DETAIL RECORDS
     C*
     C   KB
B002 COR KC                DO
GXF10C           *IN33     IFEQ *ON
GXF10C                     MOVE *ON       *IN32
GXF10C                     GOTO START
GXF10C                     ENDIF
B003 C           SPOPAG    IFLT NOPAG
     C                     MOVELERR,14    ERROR     P
     C                     GOTO START
E003 C                     END
GXF10C                     EXSR GETLD
|    C                     EXSR EDIT
|    C           MSGFLG    IFEQ 'Y'
|    C                     MOVE *ON       *IN45
|    C                     MOVE *BLANK    MSGFLG  1
|    C                     GOTO START
|    C                     ELSE
|    C                     MOVE *OFF      *IN45
GXF10C                     ENDIF
12171C*
  |  C           *IN46     IFEQ *OFF
  |  C           *IN47     ANDEQ*OFF
XXXX C           CHGDTE    ANDNESOSDAT
  |  C                     EXSR SETPER
  |  C           CHKDTE    IFLT CALDTE
  |  C                     MOVE '1'       *IN46
  |  C                     MOVE '1'       *IN48
  |  C                     MOVELERR,35    ERROR     P
  |  C                     GOTO START
  |  C                     ENDIF
  |  C                     ENDIF
12171C*
      *
     C*
     C*  CHECK THE EXTENDED RETAIL, IF IN ERROR AND IT WAS NOT
     C*    COMMAND 8 DISPLAY THE MESSAGE AND GO TO THE START
     C*
     C                     EXSR EDTRTL
     C   53                GOTO START
     C*
     C*   SAVE THE CURRENT PAGE TO THE DATA STRUCTURE
     C*
     C                     EXSR SAVPAG
     C*
     C*   SAVE THE DATA STRUCTURE TO THE FILE
     C*
     C                     EXSR UNLOAD
JXJ  C                     EXSR RCPHST
RXB  C                     MOVE 'Y'       SNDFLG
     C                     GOTO SCR1
E002 C                     END
     C*-------------------------------------------------------
     C*
     C                     SETOF                     1633
     C                     GOTO START
     C*
     C*
X001 C                     ELSE
     C           STRSEL    TAG
     C           SUBKEY    CHAINRPOMHDR              57
B002 C           *IN57     IFEQ '1'
     C                     MOVELERR,3     MSG
     C                     SETON                     2021
     C                     GOTO SCR1
     C*                    ELSE
     C*          SUBKEY    CHAINASNDTLL8             59
     C*          *IN59     IFEQ '0'
     C*                    MOVE ERR,29    MSG
     C*                    SETON                     2021
     C*                    GOTO SCR1
X002 C                     ELSE
     C*          POSTAT    LOKUPSTAT                     77STATUS
     C*          *IN77     IFEQ '0'
     C*                    MOVE ERR,21    MSG
     C*                    SETON                     2021
     C*                    GOTO SCR1
     C*                    ELSE
B003 C           POEVEN    IFEQ '001'
     C                     MOVELERR,22    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
X003 C                     ELSE
     C*-------------------------------------------------------
40309C           ZORA      IFEQ 'D'
40309C           ZORA      OREQ 'X'
40309C           ZORA      OREQ 'E'
40309C           ZORA      OREQ 'Z'
40714C           POSTAT    LOKUPOPN                      91
40714C           *IN91     IFEQ *OFF
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           POEVEN    IFGT '100'
40309C           POEVEN    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVEN    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFNE 'Y'
40309C           POEVN2    IFGT '100'
40309C           POEVN2    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVN2    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     MOVELERR,42    MSG
40309C                     SETON                     2021
40309C                     GOTO SCR1
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     ENDIF
40309C                     ENDDO
  |  C*
40309C                     ENDIF
40309C                     ENDIF
40714C                     ENDIF
40309C                     ENDIF
     C*-------------------------------------------------------
     C           SUBKEY    CHAINEDI539W              59
B004 C           *IN59     IFEQ *OFF                       PO TO BE TRANSMITTED
     C                     MOVELERR,28    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
X004 C                     ELSE
     C*
     C           *INKK     CABEQ'1'       SELST
     C                     MOVE POUSER    HDUSER
     C           SUBKEY    CHAINEDI703WH             90
B005 C           *IN90     IFEQ '0'
B006 C           SNDFLG    IFEQ 'Y'
     C                     MOVEAERR,25    ERS
     C                     MOVEAPOUSER    ERS,35
     C                     MOVELMSS       MSG
X006 C                     ELSE
     C                     MOVEAERR,26    ERS
     C                     MOVEAPOUSER    ERS,35
     C                     MOVELMSS       MSG
E006 C                     END
     C                     MOVE HDUSER    POUSER
     C                     SETON                     2021
     C                     GOTO SCR1
X005 C                     ELSE
     C           SELST     TAG
40308C*
  |  C           ZORA      IFEQ 'U'
  |  C           POMKEY    SETLLRPOMDSQ                  99
  |  C           *IN99     IFEQ *ON
  |  C                     MOVELERR,37    MSG
  |  C                     GOTO SCR1
  |  C                     ENDIF
  |  C                     ENDIF
40308C*
40308C           ZORA      IFNE 'U'
40308C           ZORA      ANDNE'T'
     C                     EXSR SELSTR
     C                     ENDIF
40308C           ZORA      IFEQ 'U'
 |   C           ZORA      OREQ 'T'
 |   C                     EXSR ALLSTR
40308C                     ENDIF
E005 C                     ENDIF
     C*
E004 C                     END                             EDI539W EXIST
     C*                    END                             ASNDTL EXIST
E003 C                     END                             POEVEN = '001'
     C*                    END                             *IN77 EQ '0'
E002 C                     END                             *IN57 EQ '1'
     C*
B002 C           POSTAT    IFEQ '2'
     C                     MOVE 'N'       SNDFLG
E002 C                     END
     C*
B002 C           ZORA      IFEQ 'C'
     C*
     C                     Z-ADD1         X
10102C******     X         DOWLE300
RB06 C*****      X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR
     C           PSTKEY    CHAINRPOMHDR              62
B004 C           *IN62     IFEQ '0'
     C           POSTAT    LOKUPSTAT                     77STATUS
B005 C           *IN77     IFEQ '1'
     C*                    MOVE '8'       POSTAT
7302 C                     Z-ADD*DATE     POLCHG
7302 C*          UDATE     MULT 10000.01  POLCHG
     C                     MOVELPOUSER    POMDBY
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
E005 C                     END
E004 C                     END
     C                     ADD  1         X
E003 C                     END
     C*
X002 C                     ELSE
     C*
B003 C           ZORA      IFEQ 'Z'
     C*
     C*
     C                     Z-ADD0         X
B004 C           X         DOWLT999
     C                     ADD  1         X
     C                     Z-ADD0         UPC,X
B005 C           X         IFLE 46
     C                     Z-ADD0         PUPC,X
E005 C                     END
E004 C                     END
     C*
     C* GATHER ALL UPC NUMBERS ON P.O. FOR SELECTED STORES
     C                     Z-ADD1         X
     C                     Z-ADD0         Y
10102C*****      X         DOWLT300
RB06 C*****      X         DOWLT500
RB06 C           X         DOWLT550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR
     C           PSTKEY    CHAINRPOMDTL              57
B005 C           *IN57     DOWEQ'0'
B006 C           POMQTY    IFGT 0
     C                     Z-ADD1         Z
     C           IUPC      LOKUPUPC                      58
B007 C           *IN58     IFEQ '0'
     C           Y         ANDLT999
     C                     ADD  1         Y
     C                     Z-ADDIUPC      UPC,Y
E007 C                     END
E006 C                     END
     C           LOCKEY    READERPOMDTL                  57
E005 C                     END
     C                     ADD  1         X
E004 C                     END
     C*
     C                     Z-ADD0         RRN2    30
     C                     Z-ADD1         X
     C                     SETON                     60
     C                     WRITESFCTL2
     C                     SETOF                     6061
B004 C           X         DOWLT999
     C           UPC,X     ANDNE0
     C                     ADD  1         RRN2
     C                     Z-ADDUPC,X     DSUPC
     C*
     C           DSUPC     CHAININVUPC               99
B005 C           *IN99     IFEQ '0'
     C                     MOVE *BLANKS   IMLAB2
     C                     MOVE *BLANKS   IMLAB1
     C                     MOVE *BLANKS   IDESCR
     C           INUMBR    CHAININVMST               99
     C                     MOVELIMLAB2    ZCOLOR
     C                     MOVELIMLAB1    ZSIZE
     C                     MOVELIDESCR    ZDESC
X005 C                     ELSE
     C                     MOVE *BLANKS   ZCOLOR
     C                     MOVE *BLANKS   ZSIZE
     C                     MOVE *BLANKS   ZDESC
E005 C                     END
     C*
AXT18C                     MOVE *OFF      *IN25
AXT18C                     MOVE *BLANKS   ZEROME
     C                     WRITESFDTA2
     C                     ADD  1         X
E004 C                     END
     C* check for zero rrn2 - no non zero upc qty
     C           RRN2      IFEQ *ZERO
     C                     MOVELERR,30    MSG
     C                     GOTO SCR1
     C                     ENDIF
     C*---------------------------------------------
     C           SFZERO    TAG
     C                     SETON                     61
     C                     WRITECMDKE2
     C                     EXFMTSFCTL2
AXT18C                     MOVE *ON       *IN25
AXT18C                     MOVEL*BLANK    ERRMSG
     C*
     C   KA                GOTO STRSEL
     C*
     C   KC
B004 COR KI                DO
     C                     Z-ADD0         X
     C                     READCSFDTA2                   99
B005 C           *IN99     DOWEQ'0'
B006 C           ZEROME    IFEQ 'Z'
     C           X         ANDLT46
AXT18C                     EXSR CHKASN
AXT18C           ASNFLG    IFEQ *ON
AXT18C                     MOVE *ON       *IN25
AXT18C                     MOVELERR,32    ERRMSG
AXT18C                     UPDATSFDTA2
AXT18C                     GOTO SFZERO
AXT18C                     ENDIF
     C                     ADD  1         X
     C                     Z-ADDDSUPC     PUPC,X
     C                     ELSE
AXT18C           ZEROME    IFNE *BLANK
AXT18C                     MOVE *ON       *IN25
AXT18C                     MOVELERR,33    ERRMSG
AXT18C                     UPDATSFDTA2
AXT18C                     GOTO SFZERO
AXT18C                     ELSE
AXT18C                     MOVE *OFF      *IN25
AXT18C                     MOVEL*BLANK    ERRMSG
AXT18C                     UPDATSFDTA2
AXT18C                     ENDIF
E006 C                     END
     C                     READCSFDTA2                   99
E005 C                     END
     C           X         CABEQ0         SFZERO
     C* ZERO UPC(P.O.) QUANTITIES BY STORE & ADJUST POMHDR RECORD
     C                     Z-ADD1         X
10102C*****      X         DOWLE300
RB06 C*****      X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR
     C*
     C           PSTKEY    CHAINRPOMHDR              57
B006 C           *IN57     IFEQ '0'
     C           POSTAT    LOKUPSTAT                     77STATUS
B007 C           *IN77     IFEQ '1'
     C*
     C                     Z-ADD1         Y
9095 C*******              Z-ADD0         ADJQTY  60
9095 C                     Z-ADD0         ADJQTY  70
     C                     Z-ADD0         ADJCST  92
     C                     Z-ADD0         ADJRET  92
     C                     Z-ADD0         ADJCAS  60
B008 C           Y         DOWLE46
     C           PUPC,Y    ANDNE0
     C                     Z-ADDPUPC,Y    SVUPC
     C           SAVKEY    CHAINEDI703WD             81
     C           SAVKEY    CHAINRPOMDTL              54
B009 C           *IN54     IFEQ '0'
     C           POMQTY    ANDNE0
B010 C           *IN81     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
31031C                     Z-ADDPOMCST    EDICST
     C                     WRITEREDI703D
E010 C                     END
     C                     SUB  POMQTY    ADJQTY
     C           POMCST    MULT POMQTY    UPCADJ  92
     C                     SUB  UPCADJ    ADJCST
     C           POMRET    MULT POMQTY    UPCADJ
     C                     SUB  UPCADJ    ADJRET
     C           POMQTY    DIV  POMPK     UPCCAS  60
     C                     MVR            REMAIN  20
     C                     SUB  UPCCAS    ADJCAS
B010 C           REMAIN    IFNE 0
     C                     SUB  1         ADJCAS
E010 C                     END
9095 C*******    POMORG    SUB  POMQTY    DIFQTY  50
9095 C           POMORG    SUB  POMQTY    DIFQTY  70
     C                     Z-ADDDIFQTY    POMORG
     C                     Z-ADD0         POMQTY
     C                     UPDATRPOMDTL
     C**
9758 C** ZERO UPC , ZERO QTY IN POMDSQ
9758 C**
9758 C           ZEROME    IFEQ 'Z'
9758 C           KEYDSQ    CHAINPOMDSQ               95
9758 C           *IN95     IFEQ *OFF
9758 C                     MOVE *ALL'0'   WKDQTY  70
9758 C/EXEC SQL
9758 C+ UPDATE  POMDSQ SET PODQTY = :WKDQTY WHERE PONUMB = :SPONUM
9758 C+ AND POTYPE = :SPOTYP AND UPCNUM = :SVUPC
9758 C/END-EXEC
9758 C**
9758 C                     ENDIF
9758 C                     ENDIF
     C*
E009 C                     END
     C                     ADD  1         Y
E008 C                     END
     C*
     C                     EXSR ADJHDR
     C*
8511 C** ZERO UPC , ZERO QTY IN POMDSQ
     C**
E007 C                     END
E006 C                     END
     C*
     C*
     C**
     C                     ADD  1         X
E005 C                     END
     C*
9758 C** ZERO UPC , ZERO QTY IN POMDSQ
9758 C**
9758 C***        ZORA      IFEQ 'Z'
9758 C****       KEYDSQ    CHAINPOMDSQ               95
9758 C***        *IN95     IFEQ *OFF
9758 C**                   MOVE *ALL'0'   WKDQTY  70
9758 C**/EXEC SQL
9758 C**UPDATE  POMDSQ SET PODQTY = :WKDQTY WHERE PONUMB = :SPONUM
9758 C* AND POTYPE = :SPOTYP AND UPCNUM = :SVUPC
9758 C*END-EXEC
9758 C**
9758 C*                    ENDIF
9758 C*                    ENDIF
     C**
     C                     Z-ADD0         SPOSTR
     C                     MOVE *BLANKS   STRNAM
RXB  C                     MOVE 'Y'       SNDFLG
     C                     GOTO SCR1
E004 C                     END
     C*
     C                     GOTO SFZERO
     C*
X003 C                     ELSE
     C*
B004 C           ZORA      IFEQ 'A'
     C*
     C                     Z-ADD0         RRN3
     C                     Z-ADD0         SIUPC
     C                     Z-ADD0         SPOQTY
AXT  C                     Z-ADD0         ORGQTY
     C                     Z-ADD0         HLDUPC
     C                     Z-ADD0         XXSKU
     C                     MOVE *BLANKS   IBYUM
     C                     Z-ADD0         XXMBSF
     C                     Z-ADD0         ISTDPK
     C                     Z-ADD0         XXMCST
     C                     Z-ADD0         REGOUT
     C                     MOVE *BLANKS   IVNDP#
     C                     MOVE *BLANKS   XSTYL#
     C                     MOVE *BLANKS   XSTYLE
     C                     MOVE *BLANKS   IMLAB2
     C                     MOVE *BLANKS   IMLAB1
     C                     Z-ADD0         CMPOUT
     C                     MOVE *BLANKS   ISLUM
     C                     Z-ADD0         ISDEPT
     C                     Z-ADD0         ICUCST
     C                     Z-ADD0         ISCOLR
     C                     Z-ADD0         ISSIZE
     C                     Z-ADD0         EXTCST
     C                     Z-ADD0         IUMCV2
     C                     MOVE '0'       *IN18
     C                     SETON                     60
     C                     WRITESFCTL3
     C                     SETOF                     6061
B005 C           RRN3      DOWLT26
     C                     ADD  1         RRN3
     C                     WRITESFDTA3
E005 C                     END
     C*
     C           SFADD     TAG
     C                     WRITESFCTL3
     C                     WRITECMDKE3
     C                     SETON                     61
     C                     EXFMTSFCTL3
     C                     MOVEA'00'      *IN,32
     C                     MOVE '0'       *IN52
     C*GXF10               MOVE *BLANKS   ERROR
     C*
     C*
     C   KA                GOTO STRSEL
     C*
     C                     Z-ADD1         X
     C           X         CHAINSFDTA3               99
     C                     Z-ADD0         DSUPC
     C                     Z-ADDUPCVND    DSVND
     C*
B005 C           *IN99     DOWEQ'0'
GXF10C   32                MOVE '0'       *IN32
B006 C           SIUPC     IFNE 0
     C   18                Z-ADDDOLLAR    XXMCST
B007 C           XXMCST    IFEQ 0
     C           SIUPC     ORNE HLDUPC
     C                     Z-ADDSIUPC     UPCCDE
MXM  C*                    Z-ADDDSUPC     UPCX   130
MXM  C                     Z-ADDDSUPC     UPCX   150
GXF  C*          UPCKY     CHAININVUPC               32
GXF  C           UPCKY     CHAININVUPC               88
B008 C*GXF       *IN32     IFEQ '1'
      *
GXF  C           *IN99     IFEQ '1'
10012C           SPOQTY    ANDNE*ZERO
     C  N52                MOVELERR,7     ERROR     P
GXF  C*                    SETON                     3352
GXF  C                     SETON                     323352
X008 C                     ELSE
     C           INUMBR    CHAININVMST               99
B009 C           *IN99     IFEQ '0'
AXT05C           IDEPT     IFNE SDEPT
 |   C  N52                MOVELERR,08    ERROR     P
 |   C                     SETON                     323352
AXT05C                     ELSE
B010 C           IDSCCD    IFNE 'M'
     C           IDSCCD    ANDNE'D'
JXJ  C           IDSCCD    ANDNE'P'
GXF  C                     EXSR ALTVSR
|    C           UPDFLG    IFEQ 'N'
|    C  N52                MOVELERR,31    ERROR     P
|    C                     MOVE *BLANK    UPDFLG
|    C                     SETON                     323352
GXF  C                     ELSE
     C                     Z-ADDSIUPC     HLDUPC
     C                     Z-ADDINUMBR    XXSKU
     C                     Z-ADD1         XXMBSF
AXT21C           SPOTYP    IFEQ 'I'
  |  C                     EXSR CHKSKU
  |  C           LNCOST    IFNE *ZERO
  |  C                     Z-ADDLNCOST    ICUCST
  |  C                     ENDIF
AXT21C                     ENDIF
     C                     Z-ADDICUCST    XXMCST
B011 C           IUMCV2    IFGT 0
     C                     DIV  IUMCV2    XXMBSF    H
     C                     MULT IUMCV2    XXMCST    H
E011 C                     END
     C                     MOVE ISTYL#    XSTYL#
     C                     MOVE ISTYLE    XSTYLE
     C                     MOVELIMLAB2    COLOR
     C                     MOVELIMLAB1    SIZE
     C                     MOVELIDESCR    DESC
     C                     EXSR CHKQTY
     C                     CALL 'PRC527'
     C                     PARM           XXSKU
     C                     PARM '3'       HLDCDE  1
     C                     PARM           STR,1
     C                     PARM           SDAT,1
7302 C                     PARM *ZEROS    REGOUT  72
7302 C*                    PARM *ZEROS    REGOUT  72
     C                     PARM *ZEROS    CMPOUT  72
     C           SPOQTY    MULT REGOUT    EXTRTL
     C           SPOQTY    MULT XXMCST    EXTCST
     C  N18                Z-ADDREGOUT    DOLLAR
     C   18                Z-ADDXXMCST    DOLLAR
AXT05C                     ENDIF
X010 C                     ELSE
     C  N52                MOVELERR,15    ERROR     P
     C                     SETON                     323352
E010 C                     END
AXT05C                     ENDIF
X009 C                     ELSE
     C  N52                MOVELERR,7     ERROR     P
     C                     SETON                     323352
E009 C                     END
E008 C                     END
     C*
X007 C                     ELSE
AXT21C                     EXSR CHKQTY
AXT21C           SPOQTY    MULT REGOUT    EXTRTL
AXT21C           SPOQTY    MULT XXMCST    EXTCST
     C*
E007 C                     END
GXF10C           *IN88     IFEQ *OFF
|    C           SPOTYP    IFEQ 'I'
|    C                     EXSR CHKSKU
|    C           *IN31     IFEQ *ON
|    C                     MOVE *ON       *IN32
|    C                     MOVE *ON       *IN33
|    C                     MOVELERR,34    ERROR     P
|    C                     ENDIF
|    C                     ENDIF
|    C                     ELSE
|    C                     MOVE *ON       *IN32
|    C                     MOVE *ON       *IN33
|    C                     MOVELERR,07    ERROR     P
GXF10C                     ENDIF
      *
X006 C                     ELSE
     C                     Z-ADD0         XXMCST
E006 C                     END
     C                     UPDATSFDTA3
     C*
B006 C           X         IFLT 26
     C                     ADD  1         X
     C           X         CHAINSFDTA3               99
X006 C                     ELSE
     C                     MOVE '1'       *IN99
E006 C                     END
E005 C                     END
B005 C           *IN33     IFEQ '1'
     C                     GOTO SFADD
E005 C                     END
     C*
B005 C   KD                DO
B006 C           *IN18     IFEQ '0'
     C                     MOVE '1'       *IN18
X006 C                     ELSE
     C                     MOVE '0'       *IN18
E006 C                     END
     C                     Z-ADD1         X
     C           X         CHAINSFDTA3               99
B006 C           *IN99     DOWEQ'0'
B007 C           SIUPC     IFNE 0
     C   18                Z-ADDXXMCST    DOLLAR
     C  N18                Z-ADDREGOUT    DOLLAR
     C                     UPDATSFDTA3
E007 C                     END
B007 C           X         IFLT 26
     C                     ADD  1         X
     C           X         CHAINSFDTA3               99
X007 C                     ELSE
     C                     MOVE '1'       *IN99
E007 C                     END
E006 C                     END
E005 C                     END
     C*
     C   KC
B005 COR KI                DO
     C                     Z-ADD1         X
     C                     Z-ADD0         DSUPC
     C                     Z-ADDUPCVND    DSVND
10102C*****      X         DOWLE300
RB06 C******     X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR
GXF10C           SPOTYP    IFEQ 'I'
|    C                     EXSR CHKSKU
|    C           *IN31     IFEQ *ON
|    C                     MOVE *ON       *IN32
|    C                     MOVE *ON       *IN33
|    C                     MOVELERR,34    ERROR     P
|    C                     GOTO SFADD
|    C                     ENDIF
GXF10C                     ENDIF
     C*
     C           PSTKEY    CHAINRPOMHDR              57
B007 C           *IN57     IFEQ '0'
     C           POSTAT    LOKUPSTAT                     77STATUS
B008 C           *IN77     IFEQ '1'
     C*
     C                     Z-ADD999       SPOPAG
      *
      * DETERMINE IF STORE EXIST AND HIGHEST PAGE #
     C           DTLKY     SETGTPOMDTLL9
     C                     READPPOMDTLL9                 99
B009 C           SPOTYP    IFEQ POTYPE
     C           SPONUM    ANDEQPONUMB
     C           SPOSTR    ANDEQPOLOC
     C                     Z-ADDPOMPGE    SVPGE   30
X009 C                     ELSE
     C                     GOTO NXTSTR
E009 C                     END
     C                     Z-ADD0         POMREC
     C                     Z-ADD0         POMORG
     C                     Z-ADD0         POFREE
     C                     Z-ADD0         POMRES
     C                     Z-ADD0         POTALW
     C                     Z-ADD0         POPAG#
     C                     Z-ADD0         POLIN#
     C                     Z-ADD0         PONBRC
     C                     Z-ADD0         ADJQTY
     C                     Z-ADD0         ADJCST  92
     C                     Z-ADD0         ADJRET  92
     C                     Z-ADD0         ADJCAS  60
     C                     Z-ADD1         Y
     C           Y         CHAINSFDTA3               99
B009 C           *IN99     DOWEQ'0'
B010 C           SIUPC     IFNE 0
      *
      * DETERMINE PAGE & LINE # FOR NEW LINE
     C*                    Z-ADDUPCVND    VNDDS
     C*                    Z-ADD999999    UPCDS
     C*                    Z-ADDVNUPC     SVUPC
     C           PSTKEY    SETGTINPDTL
     C                     READPINPDTL                   54
B011 C           UPCVND    IFEQ XVND                       SCRN = FILE
     C                     Z-ADDPOMPGE    HLDPGE  30
     C           POMLIN    ADD  1         HLDLIN
B012 C           HLDLIN    IFGT 26
     C                     Z-ADD1         HLDLIN
     C                     ADD  1         SVPGE
     C                     Z-ADDSVPGE     HLDPGE
E012 C                     END
X011 C                     ELSE                            SCRN NE FILE
     C                     Z-ADD1         HLDLIN           FIRST LINE
     C                     ADD  1         SVPGE            NEW PAGE
     C                     Z-ADDSVPGE     HLDPGE
E011 C                     END
      *
     C                     Z-ADDSIUPC     UPCCDE
     C                     Z-ADDDSUPC     SVUPC
     C           SAVKEY    CHAINEDI703WD             81
     C           SAVKEY    CHAINRPOMDTL              54
10901C  N54                MOVE '0'       BYSKU
10901C   54                Z-ADDXXSKU     SVSKU
10901C   54                MOVE '1'       BYSKU
10901C   54      SKUKEY    CHAINSKUDTL               54
B011 C           *IN54     IFEQ '1'
     C                     Z-ADDDSUPC     IUPC
     C                     Z-ADDXXSKU     INUMBR
     C                     CALL 'PRC527'
     C                     PARM           XXSKU
     C                     PARM '3'       HLDCDE  1
     C                     PARM           STR,X
     C                     PARM           SDAT,X
7302 C                     PARM *ZEROS    REGOUT
7302 C*                    PARM *ZEROS    REGOUT  72
     C                     PARM *ZEROS    CMPOUT  72
     C                     Z-ADDXXMCST    POMCST
B012 C           *IN81     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
     C                     Z-ADD0         POMQTY
     C*                    Z-ADD0         POMCST
31031C                     Z-ADDPOMCST    EDICST
     C                     WRITEREDI703D
E012 C                     END
     C                     Z-ADDHLDLIN    POMLIN
     C                     Z-ADDHLDPGE    POMPGE
     C                     MOVE IBYUM     POMUM
     C                     Z-ADDXXMBSF    POMBSF
     C                     Z-ADDISTDPK    POMPK
     C                     Z-ADDREGOUT    POMRET
     C                     Z-ADDSPOQTY    POMQTY
     C                     MOVE IVNDP#    PVNDP#
     C                     MOVE IMLAB2    POSIZE
     C                     MOVE IMLAB1    POCOLR
     C                     Z-ADDCMPOUT    POCOMP
     C                     MOVE ISLUM     POSLUM
     C                     Z-ADDISDEPT    PODCLS
     C                     Z-ADDICUCST    POBCST
     C                     Z-ADDISCOLR    POCLR
     C                     Z-ADDISSIZE    POSIZ
     C                     Z-ADDPOMQTY    POMORG
     C                     Z-ADD*ZEROS    POMREC
10901C           BYSKU     IFEQ '1'
10901C                     WRITESKUDTL
10901C                     ELSE
     C                     WRITERPOMDTL
10901C                     ENDIF
     C*
     C                     ADD  SPOQTY    ADJQTY
     C           XXMCST    MULT SPOQTY    UPCADJ  92
     C                     ADD  UPCADJ    ADJCST
     C           REGOUT    MULT SPOQTY    UPCADJ
     C                     ADD  UPCADJ    ADJRET
     C           SPOQTY    DIV  ISTDPK    UPCCAS  60
     C                     MVR            REMAIN  20
     C                     ADD  UPCCAS    ADJCAS
B012 C           REMAIN    IFNE 0
     C                     ADD  1         ADJCAS
E012 C                     END
X011 C                     ELSE
B012 C           POMQTY    IFEQ 0
     C           POMREC    ANDEQ0
B013 C           *IN81     IFEQ '1'
     C                     Z-ADD0         POMQTY
     C*                    Z-ADD0         POMCST
31031C                     Z-ADDPOMCST    EDICST
     C                     WRITEREDI703D
E013 C                     END
     C                     Z-ADDSPOQTY    POMQTY
     C                     ADD  SPOQTY    ADJQTY
     C           XXMCST    MULT SPOQTY    UPCADJ  92
     C                     ADD  UPCADJ    ADJCST
     C           REGOUT    MULT SPOQTY    UPCADJ
     C                     ADD  UPCADJ    ADJRET
     C           SPOQTY    DIV  ISTDPK    UPCCAS  60
     C                     MVR            REMAIN  20
     C                     ADD  UPCCAS    ADJCAS
B013 C           REMAIN    IFNE 0
     C                     ADD  1         ADJCAS
E013 C                     END
10901C                     Z-ADDDSUPC     IUPC
     C                     Z-ADDPOMQTY    POMORG
10901C           BYSKU     IFEQ '1'
10901C                     UPDATSKUDTL
10901C                     ELSE
     C                     UPDATRPOMDTL
10901C                     END
E012 C                     END
E011 C                     END
E010 C                     END
B010 C           Y         IFLT 26
     C                     ADD  1         Y
     C           Y         CHAINSFDTA3               99
X010 C                     ELSE
     C                     MOVE '1'       *IN99
E010 C                     END
E009 C                     END
     C*
     C                     EXSR ADJHDR
     C*
E008 C                     END
E007 C                     END
     C*
     C           NXTSTR    TAG
     C                     ADD  1         X
E006 C                     END
     C                     Z-ADD0         SPOSTR
     C                     MOVE *BLANKS   STRNAM
RXB  C                     MOVE 'Y'       SNDFLG
     C                     GOTO SCR1
E005 C                     END
     C                     GOTO SFADD
     C*
X004 C                     ELSE
B005 C           ZORA      IFEQ 'D'
     C                     EXSR DATCHG
     C   KA                GOTO STRSEL
     C*
X005 C                     ELSE
B006 C           ZORA      IFEQ 'X'
     C                     EXSR CXLCHG
     C   KA                GOTO STRSEL
     C*
X006 C                     ELSE
B007 C           ZORA      IFEQ 'E'
     C                     EXSR EVNCHG
     C   KA                GOTO STRSEL
E007 C******* 30728        END
30728C                     ELSE
  |  C           ZORA      IFEQ 'T'
  |  C                     EXSR CHGCST
  |  C******               GOTO STRSEL
  |  C*
  |  C           RRN4      IFEQ *ZEROS
  |  C                     EXSR SELSTR
  |  C                     ELSE
  |  C                     GOTO SCR1
  |  C                     ENDIF
  |  C*
40308C                     ELSE
  |  C           ZORA      IFEQ 'U'
  |  C                     EXSR SELUNT
  |  C           *INKA     IFEQ '0'
40308C           CNT2      ANDGT0
  |  C                     EXSR SELUNT
  |  C                     ENDIF
40308C                     ENDIF
  |  C*
  |  C                     END
30728C                     END
E006 C                     END
E005 C                     END
     C*
E004 C                     END
     C*
E003 C                     END
     C*
E002 C                     END
     C                     Z-ADD0         SPOSTR
     C                     MOVE *BLANKS   STRNAM
RXB  C                     MOVE 'Y'       SNDFLG
     C                     GOTO SCR1
E001 C                     END
     C*
     C           END       TAG
     C*
     C*  CALL SUB-PROGRAM WITH ALL 9'S SO THAT LR IS SET ON
     C*
     C                     CALL 'POM585'
     C                     PARM 99999     ISTDPK
     C                     PARM 99999     SPOQTY
     C                     PARM '999'     IBYUM
     C                     PARM '999'     ISLUM
     C                     PARM 99999     NEWQTY
     C*
     C                     CALL 'PRC527'
     C                     PARM 999999    XXSKU
     C                     PARM ' '       HLDCDE  1
     C                     PARM 0         STR,1
     C                     PARM 0         SDAT,1
7302 C                     PARM *ZEROS    REGOUT
7302 C*                    PARM *ZEROS    REGOUT  72
     C                     PARM *ZEROS    CMPOUT  72
     C*
     C                     SETON                     LR
     C*****************************************************************
     C           DATCHG    BEGSR
     C*
12171C*****                MOVE '0'       *IN,45           ERR IND
12171C                     MOVEA'000'     *IN,45           ERR IND
AXT10C                     MOVEA'00000'   *IN,23
AXT10C                     MOVEA'0000'    *IN,29
40309C                     MOVEA'00'      *IN,63
     C                     Z-ADD*ZEROS    MMDDYY           SCRN DATE
     C           STRCHG    TAG
     C                     EXFMTSCRN08
     C                     MOVE '0'       *IN,45           ERR IND
     C                     Z-ADDMMDDYY    SOSDAT           SCRN DATE
7487 C**                   Z-ADDPOCDAT    SOCDAT           CANCEL DATE
7487 C**                   Z-ADDPOORDT    SOORDT           ORDER DATE
7487 C           POCDAT    MULT 10000.0001SOCDAT           CANCEL DATE
7487 C           POORDT    MULT 10000.0001SOORDT           ORDER DATE
     C*
AXT10C           *INKA     IFEQ '1'
AXT10C                     GOTO STREND                     END SR
AXT10C                     END
GXF10C                     EXSR GETLD
     C                     EXSR EDIT
GXF10C           MSGFLG    IFEQ 'Y'
|    C                     MOVE *ON       *IN45
|    C                     MOVE *BLANK    MSGFLG  1
AXT11C           SOSTAT    IFEQ '3'
  |  C                     MOVE *ON       *IN46
  |  C           *INKH     IFEQ *ON
  |  C                     MOVE *OFF      *IN29
  |  C                     MOVE *OFF      *IN45
AXT11C                     ELSE
|    C                     GOTO STRCHG
AXT11C                     ENDIF
AXT11C                     ELSE
|    C                     GOTO STRCHG
AXT11C                     ENDIF
|    C                     ELSE
|    C                     MOVE *OFF      *IN45
GXF10C                     ENDIF
      *
B001 C           *IN52     IFEQ '1'
     C                     MOVE '1'       *IN,45           ERR IND
     C                     MOVE '0'       *IN,52           ERR IND
X001 C                     ELSE
12171C*
  |  C           *INKA     IFEQ *OFF
  |  C           *INKH     ANDEQ*ON
  |  C                     EXSR OVRDTE
  |  C                     ENDIF
12171C*
B002 C           *INKC     IFEQ '1'
     C           *INKI     OREQ '1'
12171C*
  |  C           *IN46     IFEQ *OFF
  |  C                     EXSR SETPER
  |  C           CHKDTE    IFLT CALDTE
  |  C                     MOVELERR,35    ERROR     P
  |  C                     MOVEA'11'      *IN,45
  |  C                     GOTO STRCHG
  |  C                     ENDIF
  |  C                     ENDIF
12171C*
     C*  RECOMPUTE CANCEL DATE
B003 C           CNLDAY    IFNE 0
JXJ  C           CNLDYN    ANDNE0
JXJ  C           CNLDYA    ANDNE0
40309C           CNLDYI    ANDNE0
     C                     Z-ADDSOSDAT    BEGDAT
     C*
     C* NOT NEW STORE ORDER SHIP WINDOW OR AD ORDER
40309C*  OR IMPORT ORDER
JXJ  C           PSTKEY    CHAINRPOMHDR              57
JXJ  C           SPOTYP    IFNE 'N'
JXJ  C           SPOTYP    ANDNE'A'
40309C           SPOTYP    ANDNE'I'
JXJ  C           POEVEN    ANDNE'NSB'
     C                     CALL 'DATE02'
7302 C                     PARM           BEGDAT  80
7302 C*                    PARM           BEGDAT  60
7302 C** 7327              PARM           SOCDAT
7327 C**                   PARM           OUTDAT  80
7700 C                     PARM 0         OUTDAT  80
     C                     PARM 0         DATDIF  60
     C                     PARM 0         MTHDIF  40
     C                     PARM           CNLDAY
7327 C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
     C*
JXJ  C* NEW STORE ORDER SHIP WINDOW
JXJ  C           SPOTYP    IFEQ 'N'
JXJ  C           POEVEN    OREQ 'NSB'
JXJ  C                     CALL 'DATE02'
JXJ  C                     PARM           BEGDAT  80
JXJ  C*                    PARM           BEGDAT  60
JXJ  C** 7327              PARM           SOCDAT
JXJ  C**                   PARM           OUTDAT  80
JXJ  C                     PARM 0         OUTDAT  80
JXJ  C                     PARM 0         DATDIF  60
JXJ  C                     PARM 0         MTHDIF  40
JXJ  C                     PARM           CNLDYN
JXJ  C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
     C*
JXJ  C* NEW STORE ORDER SHIP WINDOW
JXJ  C           SPOTYP    IFEQ 'A'
JXJ  C                     CALL 'DATE02'
JXJ  C                     PARM           BEGDAT  80
JXJ  C*                    PARM           BEGDAT  60
JXJ  C** 7327              PARM           SOCDAT
JXJ  C**                   PARM           OUTDAT  80
JXJ  C                     PARM 0         OUTDAT  80
JXJ  C                     PARM 0         DATDIF  60
JXJ  C                     PARM 0         MTHDIF  40
JXJ  C                     PARM           CNLDYA
JXJ  C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
     C*
40309C* IMPORT STORE ORDER SHIP WINDOW
40309C           SPOTYP    IFEQ 'I'
40309C                     CALL 'DATE02'
40309C                     PARM           BEGDAT  80
40309C                     PARM 0         OUTDAT  80
40309C                     PARM 0         DATDIF  60
40309C                     PARM 0         MTHDIF  40
40309C                     PARM           CNLDYI
40309C                     Z-ADDOUTDAT    SOCDAT
40309C                     ENDIF
     C*
     C*
X003 C                     ELSE
     C                     Z-ADDBEGDAT    SOCDAT
E003 C                     END
     C* UPDATE POMHDR RECORDS WITH NEW SHIP & CANCEL DATES
     C                     Z-ADD1         X
10102C*****      X         DOWLE300
RB06 C*****      X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR           KEY
     C                     MOVE POUSER    HDUSER
     C           PSTKEY    CHAINEDI703WH             81
     C                     MOVE HDUSER    POUSER
     C           PSTKEY    CHAINRPOMHDR              57
B004 C           *IN57     IFEQ '0'
     C           POSTAT    LOKUPSTAT                     77STATUS
B005 C           *IN77     IFEQ '1'
10312C                     Z-ADDPOSDAT    SAVPOS
     C* WRITE POM700W
     C           KEYDUP    CHAINPOM700WL             82
     C                     MOVE 'REV'     RCVTYP
B006 C           *IN82     IFEQ '0'
     C                     UPDATRPOM700W
X006 C                     ELSE
     C                     WRITERPOM700W
E006 C                     END
     C*
B006 C           *IN81     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
JXJ  C*
JXJ  C** IF IMPORT ORDER,  OLD SHIP DATE MUST BE FOB DATE IN EDI703WH
JXJ  C           SPOTYP    IFEQ 'I'
JXJ  C                     MOVE SVNDR#    KYVEND
JXJ  C                     MOVE SPOTYP    KYTYPE
JXJ  C                     Z-ADDSPONUM    KYNUMB
JXJ  C                     Z-ADDSPOSTR    KYLOC
JXJ  C           POIMP     CHAINRPOMIMP             N49
JXJ  C           *IN49     IFEQ *OFF
JXJ  C                     Z-ADDIMFOBD    POSDAT
JXJ  C                     ENDIF
JXJ  C                     ENDIF
     C*
     C                     WRITEREDI703H
E006 C                     END
7302 C           SOSDAT    MULT 10000.0001POSDAT
7302 C           SOCDAT    MULT 10000.0001POCDAT
7302 C*          SOSDAT    MULT 10000.01  POSDAT
7302 C*          SOCDAT    MULT 10000.01  POCDAT
B006 C           *INKC     IFEQ '1'
     C*                    MOVE '8'       POSTAT
E006 C                     END
7302 C                     Z-ADD*DATE     POLCHG
7302 C*          UDATE     MULT 10000.01  POLCHG
GXF10C*---Update FOB Ship Date in the POIMPPF
|    C*
|    C           SPOTYP    IFEQ 'I'
AXT11C           SNDFLG    IFEQ 'Y'
AXT11C           SOSTAT    ORNE '3'
|    C                     MOVE SVNDR#    KYVEND
|    C                     MOVE SPOTYP    KYTYPE
|    C                     Z-ADDSPONUM    KYNUMB
|    C                     Z-ADDSPOSTR    KYLOC
|    C                     EXSR REDIMP
|    C           *IN49     IFEQ *OFF
|    C                     Z-ADDPMED      IMFOBD
     C**
40309C                     EXSR SUNFOB
     C**
|    C                     Z-ADDTODAY     IMLCHG
IMPRTC           TOTCM     MULT .0283     IMTCM     H
|    C                     EXCPTFOB
IMPRTC                     Z-ADD*ZERO     TOTCM
|    C                     ENDIF
AXT11C                     ENDIF
GXF10C                     ENDIF
      *
     C                     MOVELPOUSER    POMDBY
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
      *
7709  * Update POMHST with revised ship and cancel dates
7709 C**         STRKEY    CHAINRPOMHST              99
30609C           HSTKEY    CHAINRPOMHST              99
7709 C           *IN99     IFEQ '0'
7709 C           SOSDAT    MULT 10000.0001POSDAT
7709 C           SOCDAT    MULT 10000.0001POCDAT
7709 C                     UPDATRPOMHST
7709 C                     ENDIF
      *
10312C           CHKDTE    IFNE SAVPOS
  |  C           PORETL    ANDGT*ZEROS
  |  C           SAVPOS    CHAINDATECL               76
  |  C                     Z-ADDDATPER    SAVPER
  |  C                     Z-ADDDATCYR    SAVCYR
  |  C           CHKDTE    CHAINDATECL               76    Change to
  |  C           DATPER    IFGT SAVPER                     Mths ahead.
  |  C*
  |  C           DATPER    ORLT SAVPER                     Str last mth
  |  C           DATCYR    ANDGTSAVCYR                     of yr-1 mth
  |  C                     EXSR WRTEXC                     ahead to new
  |  C                     ENDIF                           year.
10312C                     ENDIF
      *
E005 C                     END
E004 C                     END
     C                     ADD  1         X
E003 C                     END
     C                     GOTO STREND                     END SR
E002 C                     END
E001 C                     END
     C*
B001 C           *INKA     IFNE '1'                        NOT RETURN
     C                     GOTO STRCHG
E001 C                     END
     C*
     C           STREND    TAG
     C                     ENDSR
     C*****************************************************************
     C           CXLCHG    BEGSR
     C*
     C                     MOVE '0'       *IN,45           ERR IND
     C                     Z-ADD*ZEROS    MMDDYY           SCRN DATE
     C           LOCCHG    TAG
     C                     EXFMTSCRN10
     C                     MOVE '0'       *IN,45           ERR IND
     C                     MOVE '0'       *IN,30           ERR IND
     C                     Z-ADDMMDDYY    SOCDAT           CANCEL DATE
     C*
     C* VALIDATE CANCEL DATE - IF PRESENT
     C*
B001 C           SOCDAT    IFNE *ZEROS
7487 C                     CALL 'DATCHG'
7487 C                     PARM SOCDAT    INDATE
7487 C                     PARM 'MDY'     INFORM  3
7487 C                     PARM 'MDY'     OTFORM  3
7487 C                     PARM           OTDATE
     C*
     C                     MOVE 'Y'       ERRYN   1
     C                     CALL 'IDATE'
7487 C                     PARM           OTDATE
     C                     PARM           ERRYN
E001 C                     END
B001 C           ERRYN     IFEQ 'Y'
     C                     SETON                     3052
     C                     MOVELERR,6     ERROR     P
X001 C                     ELSE
7487 C                     Z-ADDOTDATE    SOCDAT
7302 C                     Z-ADD*DATE     TODDAT
7302 C*          UDATE     MULT 10000.01  TODDAT
7302 C           SOCDAT    MULT 10000.0001CXLDT1  80
7302 C*          SOCDAT    MULT 10000.01  CXLDT1  60
B002 C           CXLDT1    IFLT TODDAT
     C                     MOVELERR,11    ERROR     P
     C                     SETON                     2952
E002 C                     END
E001 C                     END
B001 C           *IN52     IFEQ '1'
     C                     MOVE '1'       *IN,45           ERR IND
     C                     MOVE '0'       *IN,52           ERR IND
X001 C                     ELSE
B002 C           *INKC     IFEQ '1'
     C           *INKI     OREQ '1'
     C* UPDATE POMHDR RECORDS WITH NEW CANCEL DATES
     C                     Z-ADD1         X
10102C*****      X         DOWLE300
RB06 C*****      X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR           KEY
     C                     MOVE POUSER    HDUSER
     C           PSTKEY    CHAINEDI703WH             81
     C                     MOVE HDUSER    POUSER
     C           PSTKEY    CHAINRPOMHDR              57
B004 C           CXLDT1    IFGT POSDAT
B005 C           *IN57     IFEQ '0'
     C           POSTAT    LOKUPSTAT                     77STATUS
B006 C           *IN77     IFEQ '1'
     C* WRITE POM700W
     C           KEYDUP    CHAINPOM700WL             82
     C                     MOVE 'REV'     RCVTYP
B007 C           *IN82     IFEQ '0'
     C                     UPDATRPOM700W
X007 C                     ELSE
     C                     WRITERPOM700W
E007 C                     END
     C*
B007 C           *IN81     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
JXJ  C*
JXJ  C** IF IMPORT ORDER,  OLD SHIP DATE MUST BE FOB DATE IN EDI703WH
JXJ  C                     MOVE POSDAT    SAVSDT  80
JXJ  C           SPOTYP    IFEQ 'I'
JXJ  C                     MOVE SVNDR#    KYVEND
JXJ  C                     MOVE SPOTYP    KYTYPE
JXJ  C                     Z-ADDSPONUM    KYNUMB
JXJ  C                     Z-ADDSPOSTR    KYLOC
JXJ  C           POIMP     CHAINRPOMIMP             N49
JXJ  C           *IN49     IFEQ *OFF
JXJ  C                     Z-ADDIMFOBD    POSDAT
JXJ  C                     ENDIF
JXJ  C                     ENDIF
     C*
     C                     WRITEREDI703H
0306 C                     Z-ADDSAVSDT    POSDAT
E007 C                     END
JXJ  C***REMOVE            Z-ADDSAVSDT    POSDAT
7302 C           SOCDAT    MULT 10000.0001POCDAT
7302 C*          SOCDAT    MULT 10000.01  POCDAT
B007 C           *INKC     IFEQ '1'
     C*                    MOVE '8'       POSTAT
E007 C                     END
7302 C                     Z-ADD*DATE     POLCHG
7302 C*          UDATE     MULT 10000.01  POLCHG
     C                     MOVELPOUSER    POMDBY
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
      *
7709  * Update POMHST with revised ship and cancel dates
7709 C**         STRKEY    CHAINRPOMHST              99
30609C           HSTKEY    CHAINRPOMHST              99
7709 C           *IN99     IFEQ '0'
7815 C*          SOSDAT    MULT 10000.0001POSDAT
7709 C           SOCDAT    MULT 10000.0001POCDAT
7709 C                     UPDATRPOMHST
7709 C                     ENDIF
      *
E006 C                     END
E005 C                     END
E004 C                     END
     C                     ADD  1         X
E003 C                     END
     C                     GOTO LOCEND                     END SR
E002 C                     END
E001 C                     END
     C*
B001 C           *INKA     IFNE '1'                        NOT RETURN
     C                     GOTO LOCCHG
E001 C                     END
     C*
     C           LOCEND    TAG
     C                     ENDSR
     C*****************************************************************
     C           EVNCHG    BEGSR
     C*
     C* THIS IS AN INTERNAL CHANGE, IT DOES NOT EFFECT THE STORES
     C* OR VENDORS AND CAN BE DONE WITHOUT CHECKING THE P.O. STATUS
     C*
     C                     MOVE '0'       *IN,45           ERR IND
     C                     MOVE *BLANKS   NEVN1            SCRN EVENT 1
     C                     MOVE *BLANKS   NEVN2            SCRN EVENT 2
     C*
     C           SCR9T     TAG
     C                     EXFMTSCRN09
     C                     MOVE '0'       *IN,45           ERR IND
     C*
     C*   VALIDATE THE P.O. EVENT CODES AGAINST THE TABLE FIELD
B001 C           NEVN1     IFNE *BLANKS
     C           NEVN1     ANDNE'ZZZ'
     C                     MOVE *BLANK    TBLVAL
     C                     MOVEL'POEVEN'  TBLNAM            INSERT
     C                     MOVELNEVN1     TBLVAL            VALUES
     C                     CALL 'TBLF04'                    SEE IF
     C                     PARM           TBLNAM  6          VALUE IS
     C                     PARM           TBLVAL  6          GOOD
     C                     PARM           TBLDSC 35
     C                     PARM           TBGOOD  1
B002 C           TBGOOD    IFNE 'Y'
     C                     MOVEL*BLANK    TBLVAL            GOOD, CALL
     C                     CALL 'TBLF03'                    THE SEARCH
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     MOVELTBLVAL    NEVN1
E002 C                     END
E001 C                     END
     C*
B001 C           NEVN2     IFNE *BLANKS
     C           NEVN2     ANDNE'ZZZ'
     C                     MOVE *BLANK    TBLVAL
     C                     MOVEL'POEVEN'  TBLNAM
     C                     MOVELNEVN2     TBLVAL
     C                     CALL 'TBLF04'
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     PARM           TBLDSC
     C                     PARM           TBGOOD
B002 C           TBGOOD    IFNE 'Y'
     C                     MOVEL*BLANK    TBLVAL
     C                     CALL 'TBLF03'
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     MOVELTBLVAL    NEVN2
E002 C                     END
E001 C                     END
      *
B001 C           *INKC     IFEQ '1'
      *
     C* UPDATE POMHDR RECORDS WITH EVENT CODES
     C                     Z-ADD1         X
10102C*****      X         DOWLE300
RB06 C*****      X         DOWLE500
RB06 C           X         DOWLE550
     C           STR,X     ANDNE0
     C                     Z-ADDSTR,X     SPOSTR           KEY
     C           PSTKEY    CHAINRPOMHDR              57
B003 C           *IN57     IFEQ '0'
B004 C           NEVN1     IFNE *BLANKS
B005 C           NEVN1     IFEQ 'ZZZ'
     C                     MOVE *BLANKS   POEVEN           EVENT  1
X005 C                     ELSE
     C                     MOVE NEVN1     POEVEN
E005 C                     END
E004 C                     END
      *
B004 C           NEVN2     IFNE *BLANKS
B005 C           NEVN2     IFEQ 'ZZZ'
     C                     MOVE *BLANKS   POEVN2           EVENT  1
X005 C                     ELSE
     C                     MOVE NEVN2     POEVN2           EVENT  2
E005 C                     END
E004 C                     END
      *
7302 C                     Z-ADD*DATE     POLCHG
7302 C*          UDATE     MULT 10000.01  POLCHG
     C                     MOVELPOUSER    POMDBY
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
8032 C*_________________________________________________
8032 C* Update POMHST with revised EVENT1 EVENT2
8032 C**         STRKEY    CHAINRPOMHST              99
30609C           HSTKEY    CHAINRPOMHST              99
8032 C           *IN99     IFEQ *OFF
8032 C**                   MOVE NEVN1     POEVEN           EVENT  1
8032 C**                   MOVE NEVN2     POEVN2           EVENT  2
      *
30502C           NEVN1     IFNE *BLANKS
30502C           NEVN1     IFEQ 'ZZZ'
30502C                     MOVE *BLANKS   POEVEN           EVENT  1
30502C                     ELSE
30502C                     MOVE NEVN1     POEVEN
30502C                     END
30502C                     END
      *
30502C           NEVN2     IFNE *BLANKS
30502C           NEVN2     IFEQ 'ZZZ'
30502C                     MOVE *BLANKS   POEVN2           EVENT  1
30502C                     ELSE
30502C                     MOVE NEVN2     POEVN2           EVENT  2
30502C                     END
30502C                     END
      *
8032 C                     EXCPT#UPHST
8032 C                     ENDIF
8032 C*_________________________________________________
E003 C                     END
     C                     ADD  1         X
E002 C                     END
     C                     GOTO SCR9E                      END SR
E001 C                     END
     C*
B001 C           *INKA     IFNE '1'                        NOT RETURN
     C                     GOTO SCR9T
E001 C                     END
     C*
     C           SCR9E     TAG
     C                     ENDSR
     C*****************************************************************
     C           EDIT      BEGSR
     C*
     C*
     C                     MOVEA'00000'   *IN,23
     C                     MOVEA'00000'   *IN,29
40309C                     MOVEA'00'      *IN,63
     C                     Z-ADD0         COUNT   50       JUNE
     C* VALIDATE SHIP DATE - CURRENTLY MUST BE ENTERED
     C*   ONLY VALIDATE IF IT IS THE FIRST PAGE OTHERWISE THE FIELD
     C*   IS PROTECTED SO THAT THE RETAIL AND COMP DON'T HAVE TO BE
     C*   RECALCED FOR ALL THE LINE ITEMS
     C*
B001 C  N39                DO
7487 C                     CALL 'DATCHG'
7487 C                     PARM SOSDAT    INDATE
7487 C                     PARM 'MDY'     INFORM  3
7487 C                     PARM 'MDY'     OTFORM  3
7487 C                     PARM           OTDATE
     C*
     C                     CALL 'IDATE'
7487 C                     PARM           OTDATE
     C                     PARM           ERRYN
B002 C           ERRYN     IFEQ 'Y'
     C                     SETON                     2952
     C                     MOVELERR,6     ERROR     P
     C                     GOTO ENDEDT
X002 C                     ELSE
     C* PJ# 91-0234  07/08/91 Linda Lin
     C* Change to allow ship date is less than today's date
     C*  VALIDATE THAT SHIP DATE IS NOT LESS THAN TODAY'S DATE
     C*  OR NOT MORE THAN 1 YEAR IN THE FUTURE.
     C*  FOR SHIP DATE CHANGES
     C*********************
7487 C                     Z-ADDOTDATE    SOSDAT
B003 C           ZORA      IFEQ 'D'
7302 C                     Z-ADD*DATE     TODDAT
7302 C*          UDATE     MULT 10000.01  TODDAT
7302 C**7487     SOSDAT    MULT 10000.0001SHPDT1  60
7487 C           SOSDAT    MULT 10000.0001SHPDT1  80
     C**
50405C           SHPDT1    CHAININVCAL               92
50405C           *IN92     IFEQ *OFF
50405C           DATDAY    IFEQ 1
50405C                     READPINVCAL                   92
50405C           *IN92     IFEQ *OFF
50405C                     Z-ADDDATBAK    SHPDT1
50405C           SHPDT1    MULT 10000.0001SOSDAT
50405C           SHPDT1    MULT 10000.0001MMDDYY
50405C                     ENDIF
50405C                     ENDIF
50405C           DATDAY    IFEQ 7
50405C                     READPINVCAL                   92
50405C           *IN92     IFEQ *OFF
50405C                     Z-ADDDATBAK    SHPDT1
50405C           SHPDT1    MULT 10000.0001SOSDAT
50405C           SHPDT1    MULT 10000.0001MMDDYY
50405C                     ENDIF
50405C                     ENDIF
50405C                     ENDIF
     C**
12171C                     Z-ADDSHPDT1    CHKDTE
7302 C*          SOSDAT    MULT 10000.01  SHPDT1  60
B004 C           SHPDT1    IFLT TODDAT
     C                     MOVELERR,11    ERROR     P
     C                     SETON                     2952
     C                     GOTO ENDEDT
E004 C                     END
7302 C**7487     TODDAT    ADD  1000000   FUTDAT  70
7487 C           TODDAT    ADD  10000     FUTDAT  80
7302 C**         TODDAT    ADD  10000     FUTDAT  70
B004 C           SHPDT1    IFGT FUTDAT
     C                     MOVELERR,23    ERROR     P
     C                     SETON                     2952
     C                     GOTO ENDEDT
E004 C                     END
E003 C                     END
     C*
     C*  VALIDATE THAT SHIP DATE IS NOT LESS THAN ORDER DATE
     C*
7302 C           SOSDAT    MULT 10000.0001SHPDAT
7302 C**         SOORDT    MULT 10000.0001ORDDAT  60
7302 C           SOORDT    MULT 10000.0001ORDDAT  80
7302 C*          SOSDAT    MULT 10000.01  SHPDAT
7302 C*          SOORDT    MULT 10000.01  ORDDAT  60
B003 C           SHPDAT    IFLT ORDDAT
     C                     MOVELERR,12    ERROR     P
     C                     SETON                     2952
     C                     GOTO ENDEDT
E003 C                     END
12171C*
  |  C*  VALIDATE THAT SHIP DATE IS NOT LESS THAN TODAY'S DATE
  |  C*
  |  C           ZORA      IFEQ ' '
  |  C                     Z-ADD*DATE     TODDAT
  |  C           SHPDAT    IFNE SAVDTE
  |  C           SHPDAT    ANDLTTODDAT
  |  C                     MOVELERR,11    ERROR     P
  |  C                     SETON                     2952
  |  C                     GOTO ENDEDT
  |  C                     ENDIF
12171C                     ENDIF
  |  C*
  |  C*  IF SHIP DATE CHANGED AND PO IS AN AD PO, GET PASSWORD
  |  C*
40714C           POSTAT    LOKUPOPN                      91
40714C           *IN91     IFEQ *OFF
40309C           SHPDAT    IFNE SAVDTE
40309C           PWSSHP    ANDNEPASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           POEVEN    IFGT '100'
40309C           POEVEN    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVEN    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFNE 'Y'
40309C           POEVN2    IFGT '100'
40309C           POEVN2    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVN2    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     MOVELERR,42    ERROR
40309C                     SETON                     2952
40309C                     Z-ADDSAVDTE    SHPDAT
40309C           SHPDAT    MULT 10000.0001SOSDAT
40309C                     GOTO ENDEDT
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     Z-ADDSHPDAT    SAVDTE
40309C                     ENDIF
40309C                     ENDDO
     C*
40309C                     ENDIF
40309C                     ENDIF
40714C                     ENDIF
     C*
     C*  CHAIN TO THE CALENDAR FILE TO DETERMINE THE DAY OF THE WEEK
     C*    THAT THE SHIP DATE FALLS ON
     C*
     C           SHPDAT    CHAININVCAL               99
     C*
     C*  IF DATE IS A SUNDAY (INDICATED BY THE DATDY FOUND IN THE
     C*     OPTIONS FILE ABOVE) ADD 1 TO THE DATE SO IT FALLS ON
     C*     MONDAY
     C*
B003 C           DATDAY    IFEQ DAYSUN
     C                     Z-ADDSOSDAT    BEGDAT
7302 C                     Z-ADD1         DATE5   60
     C                     CALL 'DATE02'
7302 C                     PARM           BEGDAT  80
7302 C*                    PARM           BEGDAT  60
     C                     PARM           SOSDAT
     C                     PARM 0         DATDIF  60
     C                     PARM 0         MTHDIF  40
     C                     PARM           DATE5
X003 C                     ELSE
     C*
     C*  IF DATE IS A SATURDAY (INDICATED BY THE DAYSAT FIELD) ADD 2
     C*     TO THE DATE SO IT FALLS ON A MONDAY
     C*
B004 C           DATDAY    IFEQ DAYSAT
     C                     Z-ADDSOSDAT    BEGDAT
     C                     Z-ADD2         DATE5   60
     C                     CALL 'DATE02'
7302 C                     PARM           BEGDAT  80
7302 C*                    PARM           BEGDAT  60
     C                     PARM           SOSDAT
     C                     PARM 0         DATDIF  60
     C                     PARM 0         MTHDIF  40
     C                     PARM           DATE5
E004 C                     END                             DATDAY EQ DAYSA
E003 C                     END                             DATDAY EQ DAYSU
GXF10C**---If POTYPE = 'I' validate Ship Date  ***--------------------
|    C**---If Ship date has been changd, get a new FOB Ship Date ***---
|    C           SPOTYP    IFEQ 'I'
50405C                     Z-ADDSPOSTR    SPOHLD
50405C                     Z-ADDPOLOC     SPOSTR
50405C                     EXSR LEADSR
50405C                     Z-ADDSPOHLD    SPOSTR
|    C                     EXSR GETFOB
|    C           IMFOBD    IFLE TODAY
AXT10C           CHGDTE    ANDNESOSDAT
|    C                     EXSR MSGSDT
|    C                     MOVE 'Y'       MSGFLG
|    C                     GOTO ENDEDT
|    C                     ENDIF
GXF10C                     ENDIF
     C*
     C* IF SHIP DATE VALIDATION, GOTO END OF SR
B003 C           ZORA      IFEQ 'D'
     C                     GOTO ENDEDT
E003 C                     END
     C*
     C*
     C*  RECOMPUTE CANCEL DATE (ONLY IF CXL IS <= SHIP DATE)
     C*
7302 C           SOCDAT    MULT 10000.0001CANDAT
     C*
  |  C*  IF CANCEL DATE CHANGED AND PO IS AN AD PO, GET PASSWORD
  |  C*
40714C           POSTAT    LOKUPOPN                      91
40714C           *IN91     IFEQ *OFF
40309C           CANDAT    IFNE SACDTE
40309C           PWSSHP    ANDNEPASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           POEVEN    IFGT '100'
40309C           POEVEN    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVEN    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFNE 'Y'
40309C           POEVN2    IFGT '100'
40309C           POEVN2    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVN2    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     MOVELERR,42    ERROR
40309C                     SETON                     3052
40309C                     Z-ADDSACDTE    SHPDAT
40309C           CANDAT    MULT 10000.0001SOCDAT
40309C                     GOTO ENDEDT
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     Z-ADDCANDAT    SACDTE
40309C                     ENDIF
40309C                     ENDDO
     C*
40309C                     ENDIF
40309C                     ENDIF
40714C                     ENDIF
  |  C*
7302 C           SOSDAT    MULT 10000.0001SHPDAT
12171C                     Z-ADDSHPDAT    CHKDTE
7302 C*          SOCDAT    MULT 10000.01  CANDAT
7302 C*          SOSDAT    MULT 10000.01  SHPDAT
B003 C           CANDAT    IFLE SHPDAT
     C                     Z-ADDSOSDAT    BEGDAT
  |  C*
B004 C           CNLDAY    IFNE 0
JXJ  C           CNLDYN    ANDNE0
JXJ  C           CNLDYA    ANDNE0
40309C           CNLDYI    ANDNE0
JXJ  C*
JXJ  C           SPOTYP    IFNE 'N'
JXJ  C           SPOTYP    ANDNE'A'
40309C           SPOTYP    ANDNE'I'
JXJ  C           POEVEN    ANDNE'NSB'
     C                     CALL 'DATE02'
7302 C                     PARM           BEGDAT  80
7302 C*                    PARM           BEGDAT  60
7327 C** OLD               PARM           SOCDAT
7327 C**                   PARM           OUTDAT
7700 C                     PARM 0         OUTDAT
     C                     PARM 0         DATDIF  60
     C                     PARM 0         MTHDIF  40
     C                     PARM           CNLDAY
7327 C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
JXJ  C*
JXJ  C           SPOTYP    IFEQ 'N'
JXJ  C           POEVEN    OREQ 'NSB'
JXJ  C                     CALL 'DATE02'
JXJ  C                     PARM           BEGDAT  80
JXJ  C*                    PARM           BEGDAT  60
JXJ  C** OLD               PARM           SOCDAT
JXJ  C**                   PARM           OUTDAT
JXJ  C                     PARM 0         OUTDAT
JXJ  C                     PARM 0         DATDIF  60
JXJ  C                     PARM 0         MTHDIF  40
JXJ  C                     PARM           CNLDYN
JXJ  C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
JXJ  C*
JXJ  C           SPOTYP    IFEQ 'A'
JXJ  C                     CALL 'DATE02'
JXJ  C                     PARM           BEGDAT  80
JXJ  C*                    PARM           BEGDAT  60
JXJ  C** OLD               PARM           SOCDAT
JXJ  C**                   PARM           OUTDAT
JXJ  C                     PARM 0         OUTDAT
JXJ  C                     PARM 0         DATDIF  60
JXJ  C                     PARM 0         MTHDIF  40
JXJ  C                     PARM           CNLDYA
JXJ  C                     Z-ADDOUTDAT    SOCDAT
JXJ  C                     ENDIF
JXJ  C*
40309C           SPOTYP    IFEQ 'I'
40309C                     CALL 'DATE02'
40309C                     PARM           BEGDAT  80
40309C                     PARM 0         OUTDAT
40309C                     PARM 0         DATDIF  60
40309C                     PARM 0         MTHDIF  40
40309C                     PARM           CNLDYI
40309C                     Z-ADDOUTDAT    SOCDAT
40309C                     ENDIF
JXJ  C*
X004 C                     ELSE
     C                     Z-ADDBEGDAT    SOCDAT
E004 C                     END
     C*
E003 C                     END
E002 C                     END                             ERRYN IFEQ 'Y'
E001 C                     END                             N39 DO      DSH
     C*
     C* VALIDATE CANCEL DATE - IF PRESENT
     C*
B001 C           SOCDAT    IFNE *ZEROS
7487 C                     CALL 'DATCHG'
7487 C                     PARM SOCDAT    INDATE
7487 C                     PARM 'MDY'     INFORM  3
7487 C                     PARM 'MDY'     OTFORM  3
7487 C                     PARM           OTDATE
     C*
     C                     MOVE 'Y'       ERRYN   1
     C                     CALL 'IDATE'
7487 C                     PARM           OTDATE
     C                     PARM           ERRYN
B002 C           ERRYN     IFEQ 'Y'
     C                     SETON                     3052
     C                     MOVELERR,6     ERROR     P
     C                     GOTO ENDEDT
X002 C                     ELSE
     C*
     C* VALIDATE THAT CANCEL DATE IS NOT LESS THAN TODAY'S DATE
     C*
     C* PJ# 91-0234  07/08/91 Linda Lin
     C* Change to allow cancel date is less than today's date
     C*          SOCDAT    MULT 10000.01  CANDAT
     C*          UDATE     MULT 10000.01  TODDAT
     C*          CANDAT    IFLT TODDAT
     C*                    MOVELERR,11    ERROR
     C*                    SETON                     3052
     C*                    GOTO ENDEDT
     C*******************  END
7487 C                     Z-ADDOTDATE    SOCDAT
E002 C                     END
E001 C                     END
     C*
     C* VALIDATE NUMBER OF STORES ENTERED VS SELECTED BY CMD 02
     C*
B001 C           SPOTYP    IFEQ 'S'
     C           SPOTYP    OREQ 'M'
E001 C                     END
     C*
     C*  ONLY GET VENDOR/DEPT DESCRIPTION IF IT'S THE FIRST PAGE
     C*   OF A NEW P.O.
     C*
B001 C  N36                DO
     C                     MOVE *BLANKS   NAMVND
     C           SVNDR#    CHAINAPSUPP               99
     C                     MOVELASNAME    NAMVND
     C*
     C*      GET DEPARTMENT DESCRIPTION
     C*
     C                     MOVE *BLANKS   DPTDSC
     C           SDEPT     CHAININVDPT               99
     C                     MOVELDPTNAM    DPTDSC
E001 C                     END
  |  C*
  |  C*  IF EVENT CODE 1 CHANGED AND PO IS AN AD PO, GET PASSWORD
  |  C*
40714C           POSTAT    LOKUPOPN                      91
40714C           *IN91     IFEQ *OFF
40309C           POEVEN    IFNE SAVEV1
40309C           PWSSHP    ANDNEPASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           SAVEV1    IFGT '100'
40309C           SAVEV1    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           SAVEV1    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     MOVELERR,42    ERROR
40309C                     SETON                     6352
40309C                     MOVELSAVEV1    POEVEN
40309C                     GOTO ENDEDT
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     MOVELPOEVEN    SAVEV1
40309C                     ENDIF
40309C                     ENDDO
     C*
40309C                     ENDIF
40309C                     ENDIF
  |  C*
  |  C*  IF EVENT CODE 2 CHANGED AND PO IS AN AD PO, GET PASSWORD
  |  C*
40309C           POEVN2    IFNE SAVEV2
40309C           PWSSHP    ANDNEPASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           SAVEV2    IFGT '100'
40309C           SAVEV2    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           SAVEV2    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     MOVELERR,42    ERROR
40309C                     SETON                     6452
40309C                     MOVELSAVEV2    POEVN2
40309C                     GOTO ENDEDT
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     MOVELPOEVN2    SAVEV2
40309C                     ENDIF
40309C                     ENDDO
     C*
40309C                     ENDIF
40309C                     ENDIF
40714C                     ENDIF
     C*
     C*
     C*   VALIDATE THE P.O. EVENT CODE AGAINST THE TABLE FIELD
     C*
B001 C           POEVEN    IFNE *BLANKS
     C                     MOVE *BLANK    TBLVAL
     C                     MOVEL'POEVEN'  TBLNAM            INSERT
     C                     MOVELPOEVEN    TBLVAL            VALUES
     C                     CALL 'TBLF04'                    SEE IF
     C                     PARM           TBLNAM  6          VALUE IS
     C                     PARM           TBLVAL  6          GOOD
     C                     PARM           TBLDSC 35
     C                     PARM           TBGOOD  1
B002 C           TBGOOD    IFNE 'Y'
     C                     MOVEL*BLANK    TBLVAL            GOOD, CALL
     C                     CALL 'TBLF03'                    THE SEARCH
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     MOVELTBLVAL    POEVEN
E002 C                     END
E001 C                     END
     C*
     C*   VALIDATE THE P.O. EVENT CODE AGAINST THE TABLE FIELD   JUNE
     C*
B001 C           POEVN2    IFNE *BLANKS
     C                     MOVE *BLANK    TBLVAL
     C                     MOVEL'POEVEN'  TBLNAM
     C                     MOVELPOEVN2    TBLVAL
     C                     CALL 'TBLF04'
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     PARM           TBLDSC
     C                     PARM           TBGOOD
B002 C           TBGOOD    IFNE 'Y'
     C                     MOVEL*BLANK    TBLVAL
     C                     CALL 'TBLF03'
     C                     PARM           TBLNAM
     C                     PARM           TBLVAL
     C                     MOVELTBLVAL    POEVN2
E002 C                     END
E001 C                     END
     C*
     C* INITIALIZE UPC ARRAY
     C*
     C                     Z-ADD0         X       30
B001 C                     DO   46
     C                     ADD  1         X
     C                     Z-ADD0         PUPC,X
E001 C                     END
     C*
     C* VALIDATE SUBFILE DATA
     C*
     C                     Z-ADD0         Z       30
     C                     Z-ADD*ZEROS    PGUNTS
     C                     Z-ADD*ZEROS    HLDCST  92
     C                     Z-ADD*ZEROS    PGRETL
     C                     Z-ADD*ZEROS    COUNT            JUNE
B001 C           1         DO   SAVRRN    X       30
     C           X         CHAINSCRN2                99
B002 C           SPOQTY    IFEQ *ZEROS
     C           SIUPC     ANDEQ*ZEROS
     C                     Z-ADD*ZEROS    DOLLAR
     C                     Z-ADD*ZEROS    COST
     C                     Z-ADD*ZEROS    SAVRTL
     C                     Z-ADD*ZEROS    EXTRTL
     C                     MOVE *BLANKS   DESC
     C                     MOVE *BLANKS   SIZE
     C                     MOVE *BLANKS   IMLAB1
     C                     MOVE *BLANKS   COLOR
     C                     MOVE *BLANKS   IMLAB2
     C                     MOVE *BLANKS   RNDFLG
     C                     SETON                     99
     C                     SETOF                     3237
     C                     UPDATSCRN2
E002 C                     END
     C*
B002 C  N99                DO
     C*
     C                     SETOF                     32
     C                     Z-ADDSIUPC     UPCCDE
     C                     Z-ADDUPCVND    DSVND
     C                     Z-ADDDSUPC     UPC#
     C                     Z-ADDPOLIN#    HLDLIN
     C*
     C* VALIDATE THAT THE UPC DOESN'T ALREADY EXIST ON THE P.O.
     C*    IF IT IS A NEW ENTRY ON THE P.O.
     C*   FIRST CHECK THAT IT IS NOT ALREADY ON THE CURRENT PAGE
     C*
     C*
     C*
B003 C           EXSTFL    IFNE 'Y'
     C           UPC#      LOKUPPUPC                     99
B004 C           *IN99     IFEQ '1'
     C  N52                MOVELERR,9     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E004 C                     END
     C*
     C*  NEXT, CHECK THAT IT'S NOT ON A PREVIOUS PAGE
     C*
     C           UPC#      LOKUPUPC                      99
B004 C           *IN99     IFEQ '1'
     C  N52                MOVELERR,9     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E004 C                     END                             *IN99 DO
     C*
     C*   NEXT, CHECK AND SEE IF IT EXISTS ON A PAGE THAT HAS NOT BEEN
     C*     PROCESSED YET
     C*
     C           UPCKEY    CHAINPOMDTL               98
B004 C  N98                DO
     C                     EXCPTRELDTL
     C  N52                MOVELERR,9     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E004 C                     END                             END  98 DO
     C*
     C*   IF THIS CA STORE CHECK IF ITEM IS ALLOWED IN CA
     C*
GXF  C                     EXSR ALTVSR
|    C           UPDFLG    IFEQ 'N'
|    C  N52                MOVELERR,31    ERROR     P
|    C  N52                Z-ADDX         HLDRRN
|    C                     MOVE *BLANK    UPDFLG
|    C                     SETON                     3252
|    C                     GOTO SUBEDT
GXF  C                     ENDIF
     C*
     C                     Z-ADDUPC#      UPCX
     C           UPCKY     CHAININVUPC               99
      *
GXF10C           SPOTYP    IFEQ 'I'
|    C           SIUPC     ANDNE*ZEROS
|    C                     EXSR CHKSKU
|    C           *IN31     IFEQ *ON
|    C                     MOVE *ON       *IN32
|    C                     MOVE *ON       *IN33
|    C                     MOVELERR,34    ERROR     P
|    C                     GOTO SUBEDT
|    C                     ENDIF
GXF10C                     ENDIF
     C*
B004 C           *IN99     IFEQ '1'
10012C           SPOQTY    ANDNE*ZERO
     C  N52                MOVELERR,7     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
X004 C                     ELSE
     C           INUMBR    CHAININVMST               99
B005 C           *IN99     IFEQ '0'
B006 C           IDSCCD    IFEQ 'M'
     C           IDSCCD    OREQ 'D'
JXJ  C           IDSCCD    OREQ 'P'
     C  N52                MOVELERR,15    ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E006 C                     END
X005 C                     ELSE
     C  N52                MOVELERR,15    ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E005 C                     END
E004 C                     END
     C*
E003 C                     END                             EXSTFL NE 'Y'
     C*
     C*       VALIDATE THE SUBFILE INFORMATION
     C*
     C*  WRITE UPC TO UPC ARRAY
     C*
     C                     ADD  1         Z
     C                     Z-ADDUPC#      PUPC,Z
     C*
     C* MAKE SURE THAT ITEM NUMBER IS ON FILE
     C*
     C   18                Z-ADDDOLLAR    COST
     C                     Z-ADD*ZEROS    ICUCST
     C                     MOVE *BLANKS   SIZE
     C                     MOVE *BLANKS   COLOR
     C                     MOVE *BLANKS   IMLAB1
     C                     MOVE *BLANKS   IMLAB2
     C                     MOVE *BLANKS   IBYUM
     C                     MOVE *BLANKS   ISLUM
     C           UPC#      CHAININVUPC               99
     C  N99      INUMBR    CHAININVMST               99
B003 C           *IN99     IFEQ '0'
     C**         IDSCCD    IFNE 'M'
     C**         IDSCCD    ANDNE'D'
     C                     MOVELIDESCR    DESC
     C                     MOVELIMLAB2    COLOR
     C                     MOVELIMLAB1    SIZE
B004 C           COST      IFEQ *ZEROS
AXT21C           SPOTYP    IFEQ 'I'
  |  C           LNCOST    ANDNE*ZERO
  |  C                     Z-ADDLNCOST    COST
AXT21C                     ELSE
AXT16C           IVFCST    IFEQ *ZERO
     C                     Z-ADDICUCST    COST
AXT16C                     ELSE
AXT16C                     Z-ADDIVFCST    COST
AXT16C                     ENDIF
AXT21C                     ENDIF
E004 C                     END
     C**                   ELSE
     C**N52                MOVELERR,15    ERROR
     C**N52                Z-ADDX         HLDRRN
     C**                   SETON                     3252
     C**                   GOTO SUBEDT
     C**                   END
     C*
X003 C                     ELSE
     C  N52                MOVELERR,7     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E003 C                     END
     C*
     C*  VALIDATE THE VENDOR AND DEPARTMENT OF THE SKU MATCH THOSE
     C*    IN THE P.O. HEADER
     C*
B003 C           EXSTFL    IFNE 'Y'
B004 C* AXT05    SVNDR#    IFNE ASNUM
     C           SDEPT     IFNE IDEPT
     C  N52                MOVELERR,8     ERROR     P
     C  N52                Z-ADDX         HLDRRN
     C                     SETON                     3252
     C                     GOTO SUBEDT
E004 C                     END
E003 C                     END
     C*
     C*  CALL SUB-PROGRAM TO MAKE SURE QUANTITY IS A MULT OF STD PACK
     C*    AND A FACTOR OF BUY U/M
     C                     EXSR CHKQTY
     C*
     C* WHEN QTY IS ZERO OUT VERIFY IF ASN EXISTS FOR THIS UPC
     C*
AXT18C           ASNFLG    IFEQ *ON
 |   C  N52                MOVELERR,32    ERROR     P
 |   C  N52                Z-ADDX         HLDRRN
 |   C                     SETON                     3252
 |   C                     GOTO SUBEDT
AXT18C                     ENDIF
     C*
     C* WHEN QTY IS ZEROED OUT, IF AD PO, PROMPT FOR PASSWORD
     C*
40714C           POSTAT    LOKUPOPN                      91
40714C           *IN91     IFEQ *OFF
40309C           SPOQTY    IFEQ 0
40309C           ORGQTY    ANDNE0
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVEL'N'       ADFLAG  1
40309C           POEVEN    IFGT '100'
40309C           POEVEN    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVEN    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFNE 'Y'
40309C           POEVN2    IFGT '100'
40309C           POEVN2    ANDLT'999'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ELSE
40309C           POEVN2    CHAINRTBLFRZ              67
40309C           *IN67     IFEQ '0'
40309C                     MOVEL'Y'       ADFLAG
40309C                     ENDIF
40309C                     ENDIF
40309C                     ENDIF
     C*
40309C           ADFLAG    IFEQ 'Y'
40309C                     MOVE *BLANKS   PWSSHP
40309C                     MOVE *OFF      *IN79
40309C           *IN79     DOWEQ*OFF
40309C                     EXFMTW70306
40309C                     MOVE *BLANKS   PWERR1
  |  C*
40309C           *INKL     IFEQ *ON
40309C                     Z-ADDORGQTY    SPOQTY
40309C                     MOVELERR,42    ERROR
40309C  N52                Z-ADDX         HLDRRN
40309C                     SETON                     3252
40309C                     GOTO SUBEDT
40309C                     LEAVE
40309C                     ENDIF
  |  C*
40309C           PWSSHP    IFNE PASSHP
40309C                     MOVELERR,41    PWERR1
40309C                     ELSE
40309C                     MOVE *ON       *IN79
40309C                     ENDIF
40309C                     ENDDO
40309C                     ENDIF
40309C                     ENDIF
40309C                     ENDIF
40714C                     ENDIF
     C*
     C*
     C*  CALL PRICING ROUTINE TO DETERMINE REGULAR AND COMPETITIVE
     C*    PRICE BASED ON SHIP DATE
     C*
B003 C           SOSDAT    IFEQ *ZEROS
7302 C           *DATE     MULT 10000.0001DATEIN  80
7302 C*                    Z-ADDUDATE     DATEIN  60
X003 C                     ELSE
     C                     Z-ADDSOSDAT    DATEIN
E003 C                     END
STONEC                     MOVE SPOSTR    HLDLOC  40
      * GET PRICE IF NEW LINE
B003 C           EXSTFL    IFNE 'Y'
     C                     CALL 'PRC527'
     C                     PARM           INUMBR
     C                     PARM '3'       HLDCDE  1
     C                     PARM           HLDLOC
     C                     PARM           DATEIN
7302 C                     PARM *ZEROS    REGOUT
7302 C*                    PARM *ZEROS    REGOUT  72
     C                     PARM *ZEROS    CMPOUT  72
     C                     Z-ADDREGOUT    SAVRTL
E003 C                     END
     C*
     C           SPOQTY    MULT SAVRTL    EXTRTL
     C                     Z-ADDEXTRTL    COMP    92       JUNE
     C                     ADD  SPOQTY    PGUNTS
     C                     ADD  EXTRTL    PGRETL
     C*
     C*   EXTEND THE COST
     C*  GET SELL U/M FROM INVUMR
     C*
     C           *LIKE     DEFN IBYFAC    ISLFAC
     C           ISLUM     CHAININVUMR               99
     C   99                Z-ADD1         ISLFAC
     C  N99                Z-ADDIBYFAC    ISLFAC
     C*
     C*  GET BUY U/M FROM INVUMR
     C*
     C           IBYUM     CHAININVUMR               99
     C   99                Z-ADD1         IBYFAC
     C*
     C*  CONVERT QUANTITY TO EACHES
     C*
     C           SPOQTY    MULT ISLFAC    BUYQTY
     C*
     C*  CONVERT TO BUY U/M
     C*
9084 C****       BUYQTY    DIV  IBYFAC    BUYQTY 116H
9084 C           BUYQTY    DIV  IBYFAC    BUYQTY 136H
     C           COST      MULT BUYQTY    EXTCST  92H
     C                     ADD  EXTCST    HLDCST
     C*
B003 C           DOLLAR    IFEQ *ZEROS
     C   18                Z-ADDCOST      DOLLAR
     C  N18                Z-ADDSAVRTL    DOLLAR
E003 C                     END
     C*
B003 C           HRDFLG    IFEQ '*'
     C                     MOVE '*'       RNDFLG
E003 C                     END
     C*
     C*  IF THE POMDTL RECORD ALREADY EXISTS, SETON THE INDICATOR
     C*     TO PROTECT THE UPC CODE
     C*
     C           SUBEDT    TAG
B003 C           EXSTFL    IFEQ 'Y'
     C                     SETON                     37
X003 C                     ELSE
     C                     SETOF                     37
E003 C                     END
     C                     Z-ADDHLDLIN    POLIN#
     C                     UPDATSCRN2
E002 C                     END
     C*
     C           ENDDO     TAG
E001 C                     END
     C*
     C*   MOVE THE RRN OF THE FIRST RECORD WITH AN ERROR TO THE
     C*      SUBFILE START
     C*
     C   52                Z-ADDHLDRRN    SFSTRT
     C*
     C*  RECOMPUTE TOTAL P.O. FIGURES
     C*
     C           PGRETL    SUB  SVPGR     DIFFR
     C           HLDCST    SUB  SVPGC     DIFFC
     C                     Z-ADDHLDCST    PGCOST
     C           PGUNTS    SUB  SVPGU     DIFFU
     C           COUNT     SUB  PAGCNT    DIFFCN  50       JUNE
     C*
     C           SVPOR     ADD  DIFFR     TOTRET
     C           SVPOC     ADD  DIFFC     TOTCST
     C           SVPOU     ADD  DIFFU     TOTUNT
     C           SVPOCN    ADD  DIFFCN    TOTCNT  50       JUNE
     C*
     C* SAVE THE VALUES TO UPDATE INTO POMWRK
     C*
     C                     Z-ADDTOTRET    RETL    92         .
     C                     Z-ADDTOTCST    WRKCST  92         .
9095 C****                 Z-ADDTOTUNT    UNTS    50       JUNE
9095 C                     Z-ADDTOTUNT    UNTS    70       JUNE
     C*
     C           ENDEDT    TAG
     C                     ENDSR
     C*****************************************************************
     C* A NEW SELECTION OPTION WAS SPECIFIED SO GO AND REDISPLAY THE
     C* SUBFILE
     C*****************************************************************
     C           NEWOPT    BEGSR
     C*
     C*    RESET SCREEN FIELDS AND WORKFIELDS
     C*
     C                     Z-ADD*ZEROS    RRN     50
     C                     Z-ADD*ZEROS    SAVRRN
     C                     Z-ADD*ZEROS    UPCVND
     C                     Z-ADD*ZEROS    SVNDR#
     C                     MOVE *BLANKS   NAMVND
     C                     Z-ADD*ZEROS    SDEPT
     C                     MOVE *BLANKS   DPTDSC
7327 C** OLD               Z-ADDUDATE     SOORDT
7327 C           *DATE     MULT 10000.0001SOORDT
     C                     Z-ADD*ZEROS    SOSDAT
     C                     Z-ADD*ZEROS    SOEDAT
     C                     Z-ADD*ZEROS    SOCDAT
     C                     MOVE *BLANKS   POCODE
     C                     MOVE *BLANKS   POEVEN
     C                     MOVE *BLANKS   POEVN2             JUNE
     C                     Z-ADD0         SPOPAG
     C*
     C                     SETON                     50
     C                     WRITESCRN3
     C                     SETOF                     505556
     C                     SETOF                     295330
40309C                     SETOF                     6364
     C                     SETON                     51
     C*
     C                     Z-ADD1         SFSTRT
     C                     ADD  1         SPOPAG
     C                     Z-ADD0         NOPAG   30
     C*
     C*  CLEAR THE DATA STRUCTURE AND ARRAYS
     C*
     C                     EXSR INIT
     C*
     C*  SET OFF THE INDICATOR THAT MAKES P.O. NUMBER BLINK
     C*
     C                     SETOF                     38
     C*
     C*  INDICATOR 39 PROTECTS THE SHIP DATE FIELD, THIS FIELD CAN
     C*    ONLY BE CHANGED IF IT'S THE FIRST PAGE OF THE P.O.
     C*
     C                     SETOF                     39
     C*
     C*  SETOF THE TOGGLE INDICATOR SO THAT RETAIL IS DISPLAYED
     C*
     C                     SETOF                     18
     C*
     C           PSTKEY    CHAINPOMHDR               99
     C   99                SETOF                     36
     C*
B001 C  N99                DO
     C                     EXCPTRELHDR
     C                     MOVE POSTAT    SOSTAT
     C*
     C*  DETERMINE HOW MANY PAGES EXIST FOR THE P.O.
     C*
     C                     Z-ADDSPOPAG    HLDPAG
     C                     Z-ADD999       SPOPAG
     C                     Z-ADD99        POLIN#
     C           DTLKEY    SETGTPOMDTLL9
     C                     READPPOMDTLL9                 99
B002 C           SPOTYP    IFEQ POTYPE
     C           SPONUM    ANDEQPONUMB
     C           SPOSTR    ANDEQPOLOC
     C                     Z-ADDPOMPGE    NOPAG
E002 C                     END
     C                     Z-ADDHLDPAG    SPOPAG
     C*
     C*  INDICATOR 35 MAKES THE P.O. TOTALS AT THE BOTTOM OF THE
     C*    SCREEN NONDISPLAY
     C*
B002 C           SPOPAG    IFGE NOPAG
     C                     SETOF                     35
X002 C                     ELSE
     C                     SETON                     35
E002 C                     END
     C*
      *  UPC VENDOR PROTECT
B002 C           SPOPAG    IFLE NOPAG
     C                     SETON                     34
X002 C                     ELSE
     C                     SETOF                     34
E002 C                     END
     C*
     C*  SET ON IND. 36 TO PROTECT VENDOR AND DEPT FIELDS FROM BEING
     C*      ENTERED
     C*
     C                     SETON                     36
     C*
     C*  GET VENDOR NUMBER AND VENDOR DESCRIPTION
     C*
     C                     Z-ADDPOVNUM    SVNDR#
     C                     MOVE *BLANKS   NAMVND
     C           SVNDR#    CHAINAPSUPP               99
     C  N99                MOVELASNAME    NAMVND
     C*
     C*  GET DEPARTMENT NUMBER AND DEPARTMENT DESCRIPTION
     C*
     C                     Z-ADDPODPT     SDEPT
     C                     MOVE *BLANKS   DPTDSC
     C           SDEPT     CHAININVDPT               99
     C  N99                MOVELDPTNAM    DPTDSC
     C*
     C*  MAKE PONUMB BLINK IF IT WAS ACCEPTED OUT OF BAL
     C*
B002 C           POSUSP    IFNE ' '
AXY  C           POSUSP    ANDNE'R'
AXY  C           POSUSP    ANDNE'N'
     C                     SETON                     38
E002 C                     END
     C*
     C*   CONVERT DATES TO MM/DD/YY AND MOVE TO THE SCREEN FIELDS
     C*
B002 C           POORDT    IFNE *ZEROS
7302 C           POORDT    MULT 10000.0001SOORDT
7302 C*          POORDT    MULT 100.0001  SOORDT
X002 C                     ELSE
7327 C** OLD               Z-ADDUDATE     SOORDT
7327 C           *DATE     MULT 10000.0001SOORDT
E002 C                     END
     C*
12171C           POSDAT    MULT 10000.0001CHGDTE
7302 C           POSDAT    MULT 10000.0001SOSDAT
7302 C           POCDAT    MULT 10000.0001SOCDAT
7302 C           POEDAT    MULT 10000.0001SOEDAT
7302 C*          POSDAT    MULT 100.0001  SOSDAT
7302 C*          POCDAT    MULT 100.0001  SOCDAT
7302 C*          POEDAT    MULT 100.0001  SOEDAT
E001 C                     END
     C*
     C*  ZERO OUT THE TOTAL PO FIELDS
     C*
     C                     Z-ADD0         TOTCST
     C                     Z-ADD0         TOTRET
     C                     Z-ADD0         TOTUNT
     C                     Z-ADD0         TOTCNT           JUNE
     C                     Z-ADD0         SVPOC   92
     C                     Z-ADD0         SVPOR
     C                     Z-ADD0         SVPOU
     C                     Z-ADD0         SVPOCN           JUNE
     C                     EXSR LDFILE
     C                     Z-ADDSVPGC     PGCOST
     C                     Z-ADDSVPOC     TOTCST
     C*
     C                     ENDSR
     C*****************************************************************
     C* LDFILE - LOAD THE SUBFILE WITH PO DETAIL RECORDS.  IF NONE,      *
     C*          LOAD SUBFILE WITH BLANK RECORDS.
     C********************************************************************
     C           LDFILE    BEGSR
     C*
     C                     Z-ADD0         RRN
     C*
     C*  ZERO OUT PAGE TOTAL FIELDS
     C*
     C                     Z-ADD0         PGUNTS
     C                     Z-ADD0         PGCOST
     C                     Z-ADD0         PGRETL
     C                     Z-ADD0         SVPGU
     C                     Z-ADD0         SVPGC   92
     C                     Z-ADD0         SVPGR
     C                     Z-ADD0         COUNT   50
     C                     Z-ADD0         PAGCNT  50
     C                     Z-ADD0         POLIN#
     C                     Z-ADD0         LEAD
IMPRTC                     Z-ADD0         TOTCM
     C*
     C*  SETLL ON THE ARRAY OR FILE BY PAGE
     C*
     C                     SETOF                     19
     C                     Z-ADDPAG,SPOPAGOC
B001 C           OC        IFEQ 0
     C                     SETON                     19
     C           POPKEY    SETLLPOMDTLL9
X001 C                     ELSE
     C                     SUB  1         OC      30
E001 C                     END
     C*
     C           NXTREC    TAG
     C*
     C* CLEAR SUBFILE FIELDS
     C*
     C                     Z-ADD*ZEROS    ISTDPK
     C                     MOVE *BLANKS   IBYUM
     C                     MOVE *BLANKS   ISLUM
     C                     Z-ADD*ZEROS    IUMCV2
     C                     Z-ADD*ZEROS    COST
     C                     Z-ADD*ZEROS    POBCST
     C                     Z-ADD*ZEROS    CMPOUT
     C                     Z-ADD*ZEROS    SAVRTL
     C                     MOVE *BLANKS   IVNDP#
     C                     MOVE *BLANKS   ISTYL#
     C                     MOVE *BLANKS   ISTYLE
     C                     MOVE *BLANKS   COLOR
     C                     MOVE *BLANKS   SIZE
     C                     MOVE *BLANKS   IMLAB1
     C                     MOVE *BLANKS   IMLAB2
     C                     Z-ADD*ZEROS    ISDEPT
     C                     MOVE *BLANKS   DESC
     C                     MOVE *BLANKS   RNDFLG
     C                     MOVE *BLANKS   HRDFLG
     C                     Z-ADD*ZEROS    DOLLAR
     C                     Z-ADD*ZEROS    EXTRTL
     C                     MOVE *BLANKS   EXSTFL
     C                     Z-ADD*ZEROS    ISCOLR
     C                     Z-ADD*ZEROS    ISSIZE
     C*
     C*  IF PAGE HAS ALREADY BEEN PROCESSED, LOAD FROM THE DATA
     C*      STRUCTURE OTHERWISE, LOAD FROM THE FILE
     C*
     C                     SETOF                     55
     C   19      POPKEY    READEPOMDTLL9                 55
B001 C  N19                DO
     C                     ADD  1         OC
     C           OC        OCUR SVPOM
     C                     Z-ADDSVUPC     IUPC
B002 C           SVPAGE    IFNE SPOPAG
     C                     SETON                     55
E002 C                     END
E001 C                     END
     C*
B001 C           *IN55     IFEQ '0'
     C                     ADD  1         RRN
     C*
B002 C           RRN       IFEQ 1
     C  N56                SETON                     56
     C*
MXM??C*                    MOVELIUPC      SEVEN   70
MXM??C                     MOVELIUPC      SEVEN   90       NOW 9 POSITIONS
     C                     MOVE SEVEN     UPCVND
E002 C                     END
     C*
     C*  MOVE THE REMAINING POMDTL FIELDS TO THE SUBFILE
     C*
B002 C           *IN19     IFEQ '1'
     C                     Z-ADDIUPC      DSUPC
     C                     Z-ADDUPCCDE    SIUPC
     C                     Z-ADDPOMLIN    POLIN#
     C                     Z-ADDPOMRET    SAVRTL
     C  N18                Z-ADDPOMRET    DOLLAR
     C                     Z-ADDPOBCST    COST
     C                     MOVELPOMUM     IBYUM
     C                     MOVELPOSLUM    ISLUM
     C*
     C*  GET INFO FROM INVMST
     C*
     C           IUPC      CHAININVUPC               99
     C           INUMBR    CHAININVMST               99
B003 C  N99                DO
     C                     MOVELIMLAB1    SIZE
     C                     MOVELIMLAB2    COLOR
     C                     MOVELIDESCR    DESC
B004 C           COST      IFEQ 0
     C                     Z-ADDICUCST    COST
E004 C                     END
E003 C                     END
     C*
     C   18                Z-ADDCOST      DOLLAR
     C*
     C*  THE PAGE IS BEING REPROCESSED - LOAD FROM THE DATA STRUCTURE
     C*
X002 C                     ELSE
     C                     Z-ADDSVLINE    POLIN#
     C                     Z-ADDSVUPC     DSUPC
     C                     Z-ADDUPCCDE    SIUPC
     C                     Z-ADDSVQTY     POMQTY
     C  N18                Z-ADDSVPRC     DOLLAR
     C                     Z-ADDSVPRC     SAVRTL
     C                     Z-ADDSVCMP     CMPOUT
     C                     Z-ADDSVSTPK    ISTDPK
     C                     MOVE SVBYUM    IBYUM
     C                     MOVE SVSLUM    ISLUM
     C                     Z-ADDSVUMCV    IUMCV2
     C                     Z-ADDSVCOST    COST
     C   18                Z-ADDSVCOST    DOLLAR
     C                     MOVE SVNDP#    IVNDP#
     C                     MOVE SVSTL#    ISTYL#
     C                     MOVELSVCOLR    COLOR
     C                     MOVELSVSIZE    SIZE
     C                     MOVELSVCOLR    IMLAB2
     C                     MOVE SVSIZE    IMLAB1
     C                     MOVELSVCLR     ISCOLR
     C                     MOVELSVSIZ     ISSIZE
     C                     Z-ADDSVSDPT    ISDEPT
     C                     MOVELSVSTYL    ISTYLE
     C                     Z-ADDSVNUM     INUMBR
     C                     MOVELSVDESC    DESC
E002 C                     END
     C*
     C*  ADD THE QTY TO THE TOTAL PAGE & TOTAL P.O. QTY FIELDS
     C*
     C                     Z-ADDPOMQTY    SPOQTY
AXT  C                     Z-ADDPOMQTY    ORGQTY
     C                     ADD  SPOQTY    PGUNTS
     C                     ADD  1         COUNT            JUNE
     C                     ADD  POMQTY    TOTUNT
     C                     ADD  1         TOTCNT           JUNE
     C                     ADD  SPOQTY    SVPGU
     C                     ADD  1         PAGCNT           JUNE
     C                     ADD  POMQTY    SVPOU
     C                     ADD  1         SVPOCN  50       JUNE
     C*
     C*  COMPUTE EXTENDED RETAIL AND ADD THIS TO THE TOTAL PAGE
     C*     AND TOTAL P.O. RETAIL FIELDS
     C*
     C           SPOQTY    MULT SAVRTL    EXTRTL
     C                     ADD  EXTRTL    PGRETL
     C                     ADD  EXTRTL    TOTRET
     C                     ADD  EXTRTL    SVPGR
     C                     ADD  EXTRTL    SVPOR
     C*
     C*  COMPUTE EXTENDED COST AND ADD THIS TO THE TOTAL PAGE AND
     C*    TOTAL P.O. COST FIELDS
     C*  GET SELL U/M FROM INVUMR
     C*
     C           ISLUM     CHAININVUMR               99
     C   99                Z-ADD1         ISLFAC
     C  N99                Z-ADDIBYFAC    ISLFAC
     C*
     C*  GET BUY U/M FROM INVUMR
     C*
     C           IBYUM     CHAININVUMR               99
     C   99                Z-ADD1         IBYFAC
     C*
     C*  CONVERT QUANTITY TO EACHES
     C*
     C           POMQTY    MULT ISLFAC    BUYQTY
     C*
     C*  CONVERT TO BUY U/M
     C*
     C           BUYQTY    DIV  IBYFAC    BUYQTY    H
     C           BUYQTY    MULT COST      ECST    92H
     C                     ADD  ECST      SVPGC
     C                     ADD  ECST      SVPOC
     C*
     C*  MOVE 'Y' TO THE EXIST FILE TO SHOW IT ALREADY EXISTS IN
     C*    THE DETAIL FILE -  USED IN THE EDIT TO VALIDATE THAT
     C*    THE UPC IS NOT ALREADY ON THE P.O.
     C*
     C                     MOVE 'Y'       EXSTFL
     C*--- Get Lead time
GXF10C                     EXSR LEADSR
     C*
     C*  WRITE THE SUBFILE RECORD
     C*
     C*  SET ON THE INDICATOR TO PROTECT THE UPC CODE
     C*
     C                     SETON                     37
     C                     WRITESCRN2
     C                     SETOF                     37
B002 C           RRN       IFLT SCRNSZ
     C                     GOTO NXTREC
E002 C                     END
     C*
     C*  IF NO RECORD FOUND WRITE A BLANK SUBFILE RECORD
     C*
X001 C                     ELSE                            *IN55 = '1'
     C           EMPTY     TAG
     C                     ADD  1         RRN
     C*
     C*  IF IT'S THE FIRST RECORD -- SET THE MODE TO ENTRY
     C*
B002 C           RRN       IFEQ 1
     C  N56                SETON                     56
E002 C                     END
     C*
     C                     ADD  1         POLIN#
     C                     Z-ADD0         SIUPC
     C                     Z-ADD0         SPOQTY
AXT  C                     Z-ADD0         ORGQTY
     C                     SETOF                     37
     C                     WRITESCRN2
     C*
     C*  CONTINUE TO WRITE EMPTY RECORDS UNTIL THE SUBFILE IS FULL
     C*
B002 C           RRN       IFLT SCRNSZ
     C                     GOTO EMPTY
E002 C                     END
     C*
E001 C                     END                             *IN55 EQ '0'
     C*
     C                     Z-ADDRRN       SAVRRN
     C                     Z-ADD1         SFSTRT
     C*
     C                     ENDSR
     C*****************************************************************
     C* SAVE RECORDS IN THE SUBFILE
     C*****************************************************************
     C           UNLOAD    BEGSR
     C*
     C*  SET ON IND. 16 AND 33 FOR CMD01 AND CMD07 TO SHOW THAT CHGS
     C*     HAVE BEEN ACCEPTED
     C*
     C                     SETON                     1633
     C*
     C* RESET THE INDEX TO THE INDEX OF THE LAST UPC ELEMENT WRITTEN
     C*
     C                     Z-ADD1         X
     C           *ZEROS    LOKUPUPC,X                    99
B001 C           X         IFNE 1
     C                     SUB  1         X
E001 C                     END
     C*
     C*    MOVE THE STORE TO THE KEY FIELD
     C*
     C                     Z-ADDSPOSTR    STORE
     C*
     C*   MOVE SCREEN FIELDS TO HOLD FIELDS
     C*
     C           *LIKE     DEFN POCODE    HLDCOD
     C           *LIKE     DEFN POEVEN    HLDEVN
     C           *LIKE     DEFN POEVN2    HLDEV2             JUNE
     C                     Z-ADDSPONUM    PONUMB
     C                     Z-ADDSPOSTR    POSTOR
     C                     MOVE SPOTYP    POTYPE
     C                     MOVE POCODE    HLDCOD
     C                     MOVE POEVEN    HLDEVN
     C                     MOVE POEVN2    HLDEV2             JUNE
     C*
     C*  WRITE THE P.O. HEADER RECORD
     C*
     C                     EXSR WRTHDR
     C*
     C*  READ DATA STRUCTURE RECORDS TO WRITE TO THE FILE
     C*
     C                     Z-ADD0         DLTPAG  30
     C                     Z-ADD0         HLPAGE
     C                     Z-ADD1         VALLIN
     C                     Z-ADD1         OC
     C           OCUNLD    TAG
     C                     SETOF                     99
     C           OC        OCUR SVPOM
B001 C           SVUPC     IFEQ 0
     C                     SETON                     99
E001 C                     END
     C*
B001 C  N99                DO
     C*
B002 C           SVPAGE    IFNE HLPAGE
B003 C           VALLIN    IFEQ 0
     C                     ADD  1         DLTPAG
E003 C                     END
     C                     Z-ADDSVPAGE    HLPAGE  30
     C                     Z-ADD0         DLTLIN  20
     C                     Z-ADD0         VALLIN  20
E002 C                     END
     C*
     C*   RETRIEVE THE RECORD FROM POMDTL IF IT EXISTS
     C*   SAVE RCD BEFORE CHANGE
     C*
     C           SAVKEY    CHAINEDI703WD             96
     C           SAVKEY    CHAINPOMDTL               97
10901C  N97                MOVE '0'       BYSKU
10901C   97                Z-ADDSVNUM     SVSKU
10901C   97                MOVE '1'       BYSKU
10901C   97      SKUKEY    CHAINSKUDTL               97
     C*
     C*  MOVE PAGE AND LINE # FIELDS TO POMDTL
     C*
     C           SVPAGE    SUB  DLTPAG    POMPGE
     C           SVLINE    SUB  DLTLIN    POMLIN
     C*
     C*  IF THE RECORD EXISTS IN POMDTL BUT THE QUANTITY IS ZERO
     C*     DELETE THE POMDTL RECORD, IF THE QUANTITY IS > THAN ZERO
     C*     UPDATE THE POMDTL RECORD WITH THE NEW PAGE AND LINE #
     C*
     C                     Z-ADD0         COUNT   50       JUNE
     C**
31031C           SVUPC     IFNE IUPC
31031C                     Z-ADDSVUPC     IUPC
31031C                     Z-ADD0         EDICST
31031C                     ELSE
31031C                     Z-ADDPOMCST    EDICST
31031C                     ENDIF
     C**
B002 C           *IN97     IFEQ '0'
B003 C           *IN96     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
     C                     WRITEREDI703D
E003 C                     END
     C                     ADD  1         VALLIN
     C                     Z-ADDSVNUM     INUMBR
     C                     MOVE SVSTL#    ISTYL#
     C                     MOVE SVSTYL    ISTYLE
     C                     MOVELSVSIZE    POSIZE
     C                     MOVELSVCOLR    POCOLR
     C                     Z-ADDSVCLR     POCLR
     C                     Z-ADDSVSIZ     POSIZ
     C           SVQTY     SUB  POMQTY    DIFQTY
     C                     ADD  DIFQTY    POMORG
B003 C           POMORG    IFLT 0
     C                     Z-ADD*ZEROS    POMORG
E003 C                     END
     C                     Z-ADDSVQTY     POMQTY
     C                     Z-ADDSVPRC     POMRET
B003 C           SVUMCV    IFNE 0
     C           SVCOST    MULT SVUMCV    POMCST
X003 C                     ELSE
     C                     Z-ADD1         POMBSF
     C                     Z-ADDSVCOST    POMCST
E003 C                     END
10901C                     Z-ADDSVUPC     IUPC
     C                     Z-ADDSVCOST    POBCST
10901C           BYSKU     IFEQ '1'
10901C                     UPDATSKUDTL
10901C                     ELSE
     C                     UPDATRPOMDTL
10901C                     ENDIF
     C*
     C*  IF THE POMDTL RECORD DOES NOT EXIST, WRITE THE RECORD
     C*
X002 C                     ELSE
     C*
B003 C           SVQTY     IFNE 0
     C                     Z-ADDSVUPC     IUPC
     C                     Z-ADDSVNUM     INUMBR
B004 C           *IN96     IFEQ '1'
     C                     Z-ADD0         POMQTY
     C                     Z-ADD0         POMCST
31031C                     Z-ADDPOMCST    EDICST
     C                     WRITEREDI703D
E004 C                     END
     C*
     C                     ADD  1         VALLIN
     C                     MOVELSVSTL#    ISTYL#
     C                     MOVELSVSTYL    ISTYLE
     C                     MOVELSVSIZE    POSIZE
     C                     MOVELSVCOLR    POCOLR
     C                     MOVELSVCLR     POCLR
     C                     MOVELSVSIZ     POSIZ
     C                     Z-ADDSVSDPT    PODCLS
     C                     Z-ADDSVQTY     POMQTY
     C                     Z-ADDSVPRC     POMRET
     C                     Z-ADDSPOSTR    POLOC
     C                     MOVE SVBYUM    POMUM
     C                     MOVE SVSLUM    POSLUM
B004 C           SVUMCV    IFNE 0
     C           1         DIV  SVUMCV    POMBSF
     C           SVCOST    MULT SVUMCV    POMCST
X004 C                     ELSE
     C                     Z-ADD1         POMBSF
     C                     Z-ADDSVCOST    POMCST
E004 C                     END
     C                     Z-ADDSVCOST    POBCST
     C                     Z-ADDSVSTPK    POMPK
     C                     MOVE SVNDP#    PVNDP#
     C                     Z-ADD0         POPAG#
     C                     Z-ADD0         POLIN#
     C                     Z-ADDSVCMP     POCOMP
40909C                     MOVEL*BLANKS   STRHDO
40909C           SPOSTR    CHAINTBLSTR               67
40909C**                   MOVE 'S'       PODEST
40909C                     MOVE STRHDO    PODEST
     C                     Z-ADDPOMQTY    POMORG
     C                     Z-ADD*ZEROS    POMREC
     C*
10901C           BYSKU     IFEQ '1'
10901C                     WRITESKUDTL
10901C                     ELSE
     C                     WRITERPOMDTL
10901C                     ENDIF
E003 C                     END                             SPOQTY NE 0
E002 C                     END                             *IN97 IFEQ 0
     C*
     C*  RETRIEVE THE NEXT DATA STRUCTURE OCCURRENCE
     C*
     C                     ADD  1         OC
     C                     GOTO OCUNLD
E001 C                     END                             N99 DO
     C*
     C           ENDACC    TAG
     C                     ENDSR
     C*****************************************************************
     C* MOVE FIRST SCREEN FIELDS TO DATA BASE NAMED FIELDS
     C*****************************************************************
     C           MOVFLD    BEGSR
     C*
     C                     MOVE POTYPE    SPOTYP
     C                     Z-ADDPONUMB    SPONUM
     C                     Z-ADDPOSTOR    SPOSTR
     C                     Z-ADDPOSTOR    POLOC
     C                     Z-ADDPOPAG#    SPOPAG
     C                     ENDSR
     C*****************************************************************
     C* WRITE PO HEADER RECORDS
     C*****************************************************************
     C           WRTHDR    BEGSR
     C*
     C                     MOVE POUSER    HDUSER
     C           PS2KEY    CHAINEDI703WH             98
     C                     MOVE HDUSER    POUSER
     C           PS2KEY    CHAINPOMHDR               99
     C*   SAVE RCD BEFORE CHANGE
B001 C           *IN98     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
JXJ  C*
JXJ  C** IF IMPORT ORDER,  OLD SHIP DATE MUST BE FOB DATE IN EDI703WH
JXJ  C           SPOTYP    IFEQ 'I'
JXJ  C                     MOVE SVNDR#    KYVEND
JXJ  C                     MOVE SPOTYP    KYTYPE
JXJ  C                     Z-ADDSPONUM    KYNUMB
JXJ  C                     Z-ADDSPOSTR    KYLOC
JXJ  C           POIMP     CHAINRPOMIMP             N49
JXJ  C           *IN49     IFEQ *OFF
JXJ  C                     Z-ADDIMFOBD    POSDAT
JXJ  C                     ENDIF
JXJ  C                     ENDIF
     C*
     C                     WRITEREDI703H
E001 C                     END
     C* WRITE POM700W
     C           KEYDUP    CHAINPOM700WL             82
     C                     MOVE 'REV'     RCVTYP
B001 C           *IN82     IFEQ '0'
     C                     UPDATRPOM700W
X001 C                     ELSE
     C                     WRITERPOM700W
E001 C                     END
     C*
     C*
     C*  MOVE HOLD FIELDS TO TOTAL P.O. FIELDS
     C*
     C                     Z-ADDTOTRET    PORETL
     C                     Z-ADDTOTCST    POCOST
     C                     Z-ADDTOTUNT    POUNTS
     C                     Z-ADDTOTCNT    POMITM
     C*
     C                     MOVE *BLANKS   POUPDT
     C                     MOVE HLDEVN    POEVEN
     C                     MOVE HLDEV2    POEVN2             JUNE
     C                     Z-ADDHLDCOD    POCODE
B001 C           POCODE    IFEQ *ZEROS
     C                     MOVE 'N'       POADYN
X001 C                     ELSE
     C                     MOVE 'Y'       POADYN
E001 C                     END
7302 C                     Z-ADD*DATE     POLCHG
7302 C*          UDATE     MULT 10000.01  POLCHG
     C                     MOVELPOUSER    POMDBY
     C*
     C*  CONVERT DATE FIELDS TO YY/MM/DD
     C*
7302 C           SOORDT    MULT 10000.0001POORDT
7302 C           SOSDAT    MULT 10000.0001POSDAT
7302 C           SOCDAT    MULT 10000.0001POCDAT
7302 C           SOEDAT    MULT 10000.0001POEDAT
7302 C*          SOORDT    MULT 10000.01  POORDT
7302 C*          SOSDAT    MULT 10000.01  POSDAT
7302 C*          SOCDAT    MULT 10000.01  POCDAT
7302 C*          SOEDAT    MULT 10000.01  POEDAT
GXF10C*---Update FOB Ship Date in the POIMPPF
|    C*
|    C           SPOTYP    IFEQ 'I'
|    C                     MOVE SVNDR#    KYVEND
|    C                     MOVE SPOTYP    KYTYPE
|    C                     Z-ADDSPONUM    KYNUMB
|    C                     Z-ADDSPOSTR    KYLOC
|    C                     EXSR REDIMP
|    C           *IN49     IFEQ *OFF
|    C                     Z-ADDPMED      IMFOBD
     C**
40309C                     EXSR SUNFOB
     C**
|    C                     Z-ADDTODAY     IMLCHG
IMPRTC           TOTCM     MULT .0283     IMTCM     H
|    C                     EXCPTFOB
IMPRTC                     Z-ADD*ZERO     TOTCM
|    C                     ENDIF
GXF10C                     ENDIF
     C*
     C* NKB                MOVE '8'       POSTAT
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
     C*
     C*  WRITE THE HISTORY RECORD
     C*    IF THE HISTORY RECORD ALREADY EXISTS - DELETE IT AND
     C*    RE-WRITE IT WITH THE P.O. HEADER INFO.
     C*
30609C**         STRKEY    CHAINPOMHST               99
30609C           HSTKEY    CHAINPOMHSTL1             99
     C  N99                DELETRPOMHST
     C  N99      STRKEY    CHAINRPOMHDR              98
JXJ  C*
JXJ  C* Z-ADD 0 ORIGINAL TOTALS
JXJ  C                     Z-ADD0         POTUNT
JXJ  C                     Z-ADD0         POTCST
JXJ  C                     Z-ADD0         POTRET
     C                     WRITERPOMHST
     C*
     C                     ENDSR
     C*****************************************************************
     C* SAVES THE PAGE TO THE MULT OCCURRENCE DATA STRUCTURE
     C*****************************************************************
     C           SAVPAG    BEGSR
     C*
     C*  READS THE SUBFILE RECORDS AND WRITES THEM TO THE ARRAY AND
     C*    MULT OCCURRENCE DATA STRUCTURE
     C*  READ SUBFILE RECORDS
     C*     IF QTY AND UPC ARE BOTH ZERO, ADD 1 TO THE DLTLIN FIELD
     C*     THAT IS USED IN RECALCING THE LINE NUMBERS
     C*
     C                     SETOF                     14
     C                     Z-ADD0         DLTLIN
B001 C           1         DO   SAVRRN    X
     C           X         CHAINSCRN2                99
B002 C           SPOQTY    IFEQ 0
     C           SIUPC     ANDEQ0
     C                     ADD  1         DLTLIN
     C                     SETON                     99
E002 C                     END
     C*
B002 C  N99                DO
     C*
     C*  WRITE UPC TO UPC ARRAY
     C*
     C                     Z-ADDSIUPC     UPCCDE
     C                     Z-ADDUPCVND    DSVND
     C                     Z-ADDDSUPC     UPC#
     C                     Z-ADD1         Z
     C           UPC#      LOKUPUPC,Z                    99
B003 C  N99                DO
     C                     ADD  1         Y       30
     C                     Z-ADDUPC#      UPC,Y
     C                     Z-ADDY         Z
E003 C                     END
     C*
     C*   LOAD THE ARRAY BY PAGE WITH THE INDEX NUMBER OF THE FIRST
     C*     ITEM FOR THAT PAGE
     C*
B003 C  N14                DO
     C                     Z-ADDSPOPAG    W       30
     C                     Z-ADDZ         PAG,W
     C*
     C*  IF THE PAGE NUMBER IS GREATER THAN THE NUMBER OF PAGES FOR THE
     C*   P.O., Z-ADD THIS NUMBER AS THE NUMBER OF PAGES FOR THE P.O.
     C*
B004 C           SPOPAG    IFGT NOPAG
     C                     Z-ADDSPOPAG    NOPAG
E004 C                     END
     C*
     C*   MOVE THE PO TOTAL FIELDS TO THE PO SAVE FIELDS
     C*
     C                     Z-ADDTOTUNT    SVPOU
     C                     Z-ADDTOTRET    SVPOR
     C                     Z-ADDTOTCST    SVPOC
     C                     Z-ADDTOTCNT    SVPOCN           JUNE
     C*
     C*   MOVE THE PAGE TOTAL FIELDS TO THE ARRAYS
     C*
     C                     Z-ADDPGUNTS    UNT,W
     C                     Z-ADDPGRETL    RTL,W
     C                     Z-ADDPGCOST    CST,W
     C                     Z-ADDCOUNT     CNT,W            JUNE
     C                     SETON                     14
E003 C                     END
     C*
     C*  WRITE INFO TO THE MULT OCCURRENCE DATA STRUCTURE
     C*
     C                     Z-ADDZ         OC
     C           OC        OCUR SVPOM
     C                     Z-ADDSPOPAG    SVPAGE
     C           POLIN#    SUB  DLTLIN    SVLINE
     C                     Z-ADDSIUPC     UPCCDE
     C                     Z-ADDUPCVND    DSVND
     C                     Z-ADDDSUPC     SVUPC
     C                     Z-ADDSPOQTY    SVQTY
     C                     Z-ADDSAVRTL    SVPRC
     C                     Z-ADDCMPOUT    SVCMP
     C                     Z-ADDISTDPK    SVSTPK
     C                     MOVE IBYUM     SVBYUM
     C                     MOVE ISLUM     SVSLUM
     C                     Z-ADDIUMCV2    SVUMCV
     C                     Z-ADDCOST      SVCOST
     C                     MOVE IVNDP#    SVNDP#
     C                     MOVE ISTYL#    SVSTL#
     C                     MOVELISTYLE    SVSTYL
     C                     MOVELIMLAB2    SVCOLR
     C                     MOVELIMLAB1    SVSIZE
     C                     Z-ADDISCOLR    SVCLR
     C                     MOVELISSIZE    SVSIZ
     C                     Z-ADDISDEPT    SVSDPT
     C                     Z-ADDINUMBR    SVNUM
     C                     MOVELDESC      SVDESC
E002 C                     END
E001 C                     END
     C*
     C                     ENDSR
     C*****************************************************************
     C*  INITIALIZE THE SUBFILE FOR A NEW PAGE
     C*****************************************************************
     C*
     C           NEWPAG    BEGSR
     C*
     C                     Z-ADD*ZEROS    RRN
     C                     Z-ADD*ZEROS    SAVRRN
     C                     SETON                     50
     C                     WRITESCRN3
     C                     SETOF                     505556
     C                     SETOF                     295330
40309C                     SETOF                     6364
     C                     SETON                     5136
     C                     Z-ADD0         UPCVND
     C*
     C   KG                ADD  1         SPOPAG
     C   KE                SUB  1         SPOPAG
     C*
     C*  SETOF THE TOGGLE INDICATOR SO THAT RETAIL IS DISPLAYED
     C*
     C                     SETOF                     18
     C*
     C*  INDICATOR 39 PROTECTS THE SHIP DATE FIELD
     C*     THIS FIELD CAN ONLY BE CHANGED IF IT IS THE FIRST PAGE
     C*
B001 C           SPOPAG    IFNE 1
     C                     SETON                     39
X001 C                     ELSE
     C                     SETOF                     39
E001 C                     END
     C*
     C*  INDICATOR 35 MAKES THE P.O. TOTALS AT THE BOTTOM OF THE
     C*    SCREEN NONDISPLAY
     C*
B001 C           SPOPAG    IFGE NOPAG
     C                     SETOF                     35
X001 C                     ELSE
     C                     SETON                     35
E001 C                     END
     C*
      * IF THIS IS A NOT A NEW PAGE PROTECT THE UPC VENDOR
B001 C           SPOPAG    IFLE NOPAG
     C                     SETON                     34
X001 C                     ELSE
     C                     SETOF                     34
E001 C                     END
     C*
     C                     ENDSR
     C*****************************************************************
     C*  VALIDATE EXTENDED RETAIL
     C*****************************************************************
     C*
     C           EDTRTL    BEGSR
     C*
     C                     SETOF                     53
     C*
     C                     ENDSR
     C*****************************************************************
     C* RECALCULATE ORIGINAL PO TOTALS IN POMHST
     C*****************************************************************
     C           RCPHST    BEGSR
JXJ  C*
JXJ  C* RECALC ORIGINAL PO TOTAL UNITS, COST AND RETAIL
JXJ  C**         STRKEY    CHAINPOMHST               88
30609C           HSTKEY    CHAINPOMHSTL1             88
JXJ  C           *IN88     IFEQ *OFF
JXJ  C                     Z-ADD0         TTLUNT  70
JXJ  C                     Z-ADD0         TTLCST  92
JXJ  C                     Z-ADD0         TTLRET  92
JXJ  C                     Z-ADD0         EXTNCS  92
JXJ  C                     Z-ADD0         EXTNRT  92
JXJ  C*
JXJ  C           STRKEY    SETLLPOMDTL
JXJ  C           STRKEY    READEPOMDTL                   88
JXJ  C           *IN88     DOWEQ*OFF
JXJ  C*
JXJ  C* TOTAL PO UNITS, COST AND RETAIL
JXJ  C                     ADD  POMORG    TTLUNT
JXJ  C           POMORG    MULT POMCST    EXTNCS
JXJ  C           POMORG    MULT POMRET    EXTNRT
JXJ  C                     ADD  EXTNCS    TTLCST
JXJ  C                     ADD  EXTNRT    TTLRET
JXJ  C*
JXJ  C           STRKEY    READEPOMDTL                   88
JXJ  C                     ENDDO
JXJ  C*
JXJ  C                     Z-ADDTTLUNT    POTUNT
JXJ  C                     Z-ADDTTLCST    POTCST
JXJ  C                     Z-ADDTTLRET    POTRET
JXJ  C                     UPDATRPOMHST
JXJ  C                     ENDIF
     C*
     C                     ENDSR
     C*****************************************************************
     C*  INITIALIZE THE DATA STRUCTURE AND ARRAYS
     C*****************************************************************
     C*
     C           INIT      BEGSR
     C*
     C*  CLEAR THE MULT OCCURRENCE DATA STRUCTURE
     C*
     C                     Z-ADD0         OC
B001 C                     DO   650
     C                     ADD  1         OC
     C           OC        OCUR SVPOM
     C                     Z-ADD*ZEROS    SVPAGE
     C                     Z-ADD*ZEROS    SVLINE
     C                     Z-ADD*ZEROS    SVUPC
     C                     Z-ADD*ZEROS    SVQTY
     C                     Z-ADD*ZEROS    SVPRC
     C                     Z-ADD*ZEROS    SVCMP
     C                     Z-ADD*ZEROS    SVSTPK
     C                     MOVE *BLANKS   SVBYUM
     C                     MOVE *BLANKS   SVSLUM
     C                     Z-ADD*ZEROS    SVUMCV
     C                     Z-ADD*ZEROS    SVCOST
     C                     MOVE *BLANKS   SVNDP#
     C                     MOVE *BLANKS   SVSTL#
     C                     MOVE *BLANKS   SVSTYL
     C                     MOVE *BLANKS   SVCOLR
     C                     MOVE *BLANKS   SVSIZE
     C                     Z-ADD*ZEROS    SVCLR
     C                     Z-ADD*ZEROS    SVSIZ
     C                     Z-ADD*ZEROS    SVSDPT
     C                     MOVE *BLANKS   SVFUNC
     C                     Z-ADD*ZEROS    SVNUM
     C                     MOVE *BLANKS   SVDESC
E001 C                     END
     C*
     C*   INITIALIZE THE P.O. LEVEL UPC ARRAY
     C*
     C                     Z-ADD0         Z       30
B001 C                     DO   999
     C                     ADD  1         Z
     C                     Z-ADD0         UPC,Z
E001 C                     END
     C*
     C*   INITIALIZE THE REMAINING ARRAYS
     C*
     C                     Z-ADD0         Z       30
B001 C                     DO   45
     C                     ADD  1         Z
     C                     Z-ADD0         RTL,Z
     C                     Z-ADD0         CST,Z
     C                     Z-ADD0         UNT,Z
     C                     Z-ADD0         CNT,Z
     C                     Z-ADD0         PAG,Z
E001 C                     END
     C*
     C*  INITIALIZE THE UPC INDEX
     C*
     C                     Z-ADD0         Y
     C*
     C                     ENDSR
     C*****************************************************************
     C*
     C           SELSTR    BEGSR
     C*
     C*  SELECT STORES TO CHANGE AS A GROUP
     C*
     C                     MOVE POSTAT    SOSTAT
     C                     Z-ADD0         UPCVND
     C*
     C                     Z-ADD0         X
10102C*****      X         DOWLT300
RB06 C*****      X         DOWLT500
RB06 C           X         DOWLT550
     C                     ADD  1         X
     C                     Z-ADD0         STR,X
B002 C           ZORA      IFEQ 'A'
     C                     Z-ADD0         SDAT,X
E002 C                     END
E001 C                     END
     C*
B001 C           ZORA      IFEQ 'A'
     C                     MOVELERR,16    ERROR     P
X001 C                     ELSE
B002 C           ZORA      IFEQ 'Z'
     C                     MOVELERR,17    ERROR     P
X002 C                     ELSE
B003 C           ZORA      IFEQ 'C'
     C                     MOVELERR,18    ERROR     P
X003 C                     ELSE
B004 C           ZORA      IFEQ 'D'
     C                     MOVELERR,20    ERROR     P
X004 C                     ELSE
B005 C           ZORA      IFEQ 'E'
     C                     MOVELERR,24    ERROR     P
E005 C                     END
E004 C                     END
E003 C                     END
E002 C                     END
E001 C                     END
     C*
     C                     MOVE '0'       *IN86
B001 C           *IN57     DOWEQ'0'
     C           POSTAT    LOKUPSTAT                     77STATUS
     C           POSTOR    CHAINRTBLSTR              99
7302 C*                    MULT 10000.01  STEDAT
     C                     MOVE *BLANKS   STRDSC
B002 C           *IN77     IFEQ '1'
     C           *IN99     ANDEQ'0'
     C           STEDAT    ANDEQ*ZEROS
     C           *IN77     OREQ '1'
     C           *IN99     ANDEQ'0'
     C           STEDAT    ANDGTTODAY
     C           ZORA      OREQ 'E'
B003 C           *IN86     IFEQ '0'
     C           SUBKEY    CHAINRPOMDTL              99
     C  N99                Z-ADDIUPC      DSUPC
     C  N99                Z-ADDDSVND     UPCVND
     C                     Z-ADDPOVNUM    SVNDR#
     C                     MOVE *BLANKS   NAMVND
     C           SVNDR#    CHAINAPSUPP               99
     C  N99                MOVELASNAME    NAMVND
     C                     Z-ADDPODPT     SDEPT
     C                     MOVE *BLANKS   DPTDSC
     C           SDEPT     CHAININVDPT               99
     C  N99                MOVELDPTNAM    DPTDSC
     C                     Z-ADD0         RRN1    30
     C                     SETON                     60
     C                     MOVE '1'       *IN86
     C                     WRITESFCTL1
     C                     SETOF                     6061
E003 C                     END
     C                     ADD  1         RRN1
     C  N99                MOVE STRNAM    STRDSC 30
10821C                     MOVE *BLANK    PICKME
30728C*
     C                     WRITESFDTA1
E002 C                     END
     C           STRKEY    SETGTRPOMHDR
     C           SUBKEY    READERPOMHDR                  57
E001 C                     END
     C*
B001 C           *IN86     IFEQ '0'                        No writes to subfile
     C                     MOVELERR,27    MSG
     C                     SETON                     2021
     C                     GOTO SCR1
E001 C                     END
30728C                     Z-ADDRRN1      SVRRN1
     C           SUBFIL    TAG
     C                     SETON                     61
     C                     WRITECMDKEY
     C                     EXFMTSFCTL1
     C*
     C   KA                Z-ADD0         SPOSTR
     C   KA                MOVE *BLANKS   STRNAM
RXB  C   KA                MOVE 'Y'       SNDFLG
     C   KA                GOTO SCR1
10821C*
10821C           *INKD     IFEQ *ON
10821C                     Z-ADD*ZERO     RRN1
10821C                     MOVE *OFF      *IN99
10821C           *IN99     DOWEQ*OFF
10821C                     ADD  1         RRN1
10821C           RRN1      CHAINSFDTA1               99
10821C           *IN99     IFEQ *OFF
10821C                     MOVE *ON       *IN20            SFLNXTCHG
10821C                     MOVE 'X'       PICKME
10821C                     UPDATSFDTA1
10821C                     ENDIF
10821C                     ENDDO
10821C                     GOTO SUBFIL
10821C                     ENDIF
     C*
     C                     Z-ADD0         X
     C*
     C                     READCSFDTA1                   99
B001 C           *IN99     DOWEQ'0'
B002 C           PICKME    IFEQ 'X'
     C                     ADD  1         X
     C                     Z-ADDPOSTOR    STR,X
B003 C           ZORA      IFEQ 'A'
7302 C           POSDAT    MULT 10000.0001SDAT,X
7302 C*          POSDAT    MULT 100.0001  SDAT,X
E003 C                     END
E002 C                     END
     C                     READCSFDTA1                   99
E001 C                     END
     C*
30728C********   ZORA      IFEQ 'T'
40308C********   ZORA      OREQ 'U'
30728C********
  |  C********   1         DO   SVRRN1    X
  |  C********   X         CHAINSFDTA1               99
  |  C********
  |  C********   PICKME    IFEQ ' '
40308C********   ZORA      IFEQ 'T'
  |  C********             MOVELERR,37    ERROR     P
40308C********             ELSE
  |  C********             MOVELERR,43    ERROR     P      Not is Units
40308C********             ENDIF
  |  C********             GOTO SUBFIL
  |  C********             ENDIF
  |  C********
  |  C********             ENDDO
30728C********             ENDIF
     C*
     C           X         CABEQ0         SUBFIL
     C                     MOVE *BLANKS   ERROR
     C*
     C                     ENDSR
     C*****************************************************************
     C*
     C           CHKQTY    BEGSR
     C*
AXT18C                     MOVE *OFF      ASNFLG
     C*
B001 C           SPOQTY    IFNE 0
     C                     MOVE *BLANK    RNDFLG
     C                     CALL 'POM585'
     C                     PARM           ISTDPK
     C                     PARM           SPOQTY
     C                     PARM           IBYUM
     C                     PARM           ISLUM
7487 C**                   PARM           NEWQTY  50
7487 C                     PARM           NEWQTY  70
     C*
B002 C           NEWQTY    IFNE SPOQTY
     C                     Z-ADDNEWQTY    SPOQTY
     C                     MOVE '*'       RNDFLG
     C                     MOVE '*'       HRDFLG
E002 C                     END
     C*
     C                     ADD  1         COUNT            JUNE
AXT18C                     ELSE
AXT11C           ORGQTY    IFNE *ZERO
AXT11C           SPOQTY    ANDEQ*ZERO
  |  C                     Z-ADDUPCVND    DSVND
  |  C                     Z-ADDSIUPC     UPCCDE
  |  C                     Z-ADDDSUPC     UPCX
  |  C                     MOVE 'N'       NTYPE
  |  C           UPCKY     CHAININVUPC               99
  |  C*
  |  C           *IN99     IFEQ '0'
  |  C*
  |  C           SPOSTR    IFNE *ZERO
  |  C                     Z-ADDSPOSTR    WKSTOR
  |  C           ASNKY2    CHAINRASNDET              99
  |  C           *IN99     IFEQ *OFF
  |  C                     MOVE *ON       ASNFLG
  |  C                     ENDIF
AXT11C                     ENDIF
AXT18C                     ENDIF
     C*
     C                     ENDIF
E001 C                     END
     C*
     C                     ENDSR
     C*****************************************************************
     C*
AXT18C           CHKASN    BEGSR
     C*
     C                     MOVE *OFF      ASNFLG
AXT07C*                    Z-ADDUPCVND    DSVND
     C                     Z-ADDDSUPC     UPCX
     C                     MOVE 'N'       NTYPE
     C           UPCKY     CHAININVUPC               99
     C*
     C           *IN99     IFEQ '0'
     C*
     C           SPOSTR    IFNE *ZERO
     C                     Z-ADDSPOSTR    WKSTOR
     C           ASNKY2    CHAINRASNDET              99
     C           *IN99     IFEQ *OFF
     C                     MOVE *ON       ASNFLG
     C                     ENDIF
     C                     ENDIF
     C*
     C           ASNFLG    IFEQ *OFF
10108C*****                DO   300       CTR     30
RB06 C******               DO   500       CTR     30
RB06 C                     DO   550       CTR     30
     C           STR,CTR   IFNE *ZERO
     C                     Z-ADDSTR,CTR   WKSTOR
     C           ASNKY2    CHAINRASNDET              99
     C           *IN99     IFEQ '0'
     C                     MOVE *ON       ASNFLG
     C                     LEAVE
     C                     ENDIF
     C                     ENDIF
     C                     ENDDO
     C                     ENDIF
     C*
     C                     ENDIF
     C*
     C                     ENDSR
     C*****************************************************************
     C*
     C           ADJHDR    BEGSR
     C*
     C                     MOVE POUSER    HDUSER
     C           PSTKEY    CHAINEDI703WH             81
     C                     MOVE HDUSER    POUSER
     C           PSTKEY    CHAINRPOMHDR              62
     C*
B001 C           *IN81     IFEQ '1'
     C           SNDFLG    ANDEQ'Y'
JXJ  C*
JXJ  C** IF IMPORT ORDER,  OLD SHIP DATE MUST BE FOB DATE IN EDI703WH
JXJ  C                     MOVE POSDAT    SAVSDT
JXJ  C           SPOTYP    IFEQ 'I'
JXJ  C                     MOVE SVNDR#    KYVEND
JXJ  C                     MOVE SPOTYP    KYTYPE
JXJ  C                     Z-ADDSPONUM    KYNUMB
JXJ  C                     Z-ADDSPOSTR    KYLOC
JXJ  C           POIMP     CHAINRPOMIMP             N49
JXJ  C           *IN49     IFEQ *OFF
JXJ  C                     Z-ADDIMFOBD    POSDAT
JXJ  C                     ENDIF
JXJ  C                     ENDIF
     C*
     C                     WRITEREDI703H
0306 C                     Z-ADDSAVSDT    POSDAT
E001 C                     END
JXJ  C*** REMOVE           Z-ADDSAVSDT    POSDAT
     C*
B001 C           *IN62     IFEQ '0'
     C* WRITE POM700W
     C           KEYDUP    CHAINPOM700WL             82
     C                     MOVE 'REV'     RCVTYP
B002 C           *IN82     IFEQ '0'
     C                     UPDATRPOM700W
X002 C                     ELSE
     C                     WRITERPOM700W
E002 C                     END
     C*
     C                     ADD  ADJQTY    POUNTS
     C                     ADD  ADJCST    POCOST
     C                     ADD  ADJRET    PORETL
     C                     ADD  ADJCAS    POCASE
B002 C           POUNTS    IFLT POCASE
     C                     Z-ADDPOUNTS    POCASE
E002 C                     END
     C*  KC                MOVE '8'       POSTAT
7327 C** OLD     UDATE     MULT 10000.01  POLCHG
7327 C                     Z-ADD*DATE     POLCHG
     C                     MOVELPOUSER    POMDBY
     C                     UPDATRPOMHDR
MXM  C                     TIME           HMSMDY 140
MXM  C                     MOVELHMSMDY    POTIME
MXM  C                     WRITERPOMCHG
     C*
     C*  WRITE THE HISTORY RECORD
     C*    IF THE HISTORY RECORD ALREADY EXISTS - DELETE IT AND
     C*    RE-WRITE IT WITH THE P.O. HEADER INFO.
     C*
30609C**         STRKEY    CHAINPOMHST               99
30609C           HSTKEY    CHAINPOMHSTL1             99
     C  N99                DELETRPOMHST
     C  N99      STRKEY    CHAINRPOMHDR              98
JXJ  C*
JXJ  C* ZERO ORIGINAL PO TOTALS IN POMHST
JXJ  C                     Z-ADD0         POTUNT
JXJ  C                     Z-ADD0         POTCST
JXJ  C                     Z-ADD0         POTRET
     C                     WRITERPOMHST
     C                     EXSR RCPHST
     C*
E001 C                     END
     C*
     C                     ENDSR
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-***
8511 C*--- CHECK IF PO IST AT THE DOOR                                 ***
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-***
8511 C           SRDOOR    BEGSR
     C**
8511 C           ASNKY1    CHAINRASNDET              99
 |   C           *IN99     IFEQ *OFF                       MESSAGE
 |   C                     MOVE *ON       *IN96     P
 |   C                     ENDIF
 |   C**
 |   C           *LOVAL    SETLLWHSDFT
8511 C                     READ WHSDFT                   98
8511 C           *IN98     DOWEQ*OFF
8511 C           WHDKY1    CHAINWHDORDA2             99
 |   C           *IN99     IFEQ *OFF                       MESSAGE
 |   C                     MOVE *ON       *IN95     P
 |   C                     LEAVE
 |   C                     ENDIF
 |   C                     READ WHSDFT                   98
 |   C                     ENDDO
 |   C**
 |   C           *IN95     IFEQ *OFF
 |   C           *IN96     ANDEQ*OFF
8511 C           WHDKY1    CHAINWHDORDH7             99
 |   C           *IN99     IFEQ *OFF
 |   C                     MOVE *ON       *IN94
 |   C                     ENDIF
 |   C                     ENDIF
 |   C**
8511 C                     ENDSR
     C*****************************************************************
GXF  C*---IF PO is for Canada, check HTS Code
|    C*****************************************************************
|    C           ALTVSR    BEGSR
|    C*****************************************************************
|    C*
AXT16C                     Z-ADD*ZERO     IVFCST
|    C*
|    C           STCOMP    IFEQ 2
|    C           SIUPC     IFNE *ZERO
|    C*
|    C           UPC@@     CHAININVUPC               99
|    C           *IN99     IFEQ *OFF
|    C           INUMBR    CHAININMSTC               70
|    C           *IN70     IFEQ *ON
|    C           ICNHTS    OREQ *BLANK
|    C                     MOVE *ON       *IN12
|    C                     MOVE 'N'       UPDFLG
AXT16C                     ELSE
AXT16C           ICNHTS    IFNE *BLANK
AXT16C           VENKEY    CHAININVVEN               70
AXT16C           *IN70     IFEQ *OFF
AXT16C                     Z-ADDIVFCST    ICUCST
AXT16C                     ENDIF
AXT16C                     ENDIF
|    C                     ENDIF
|    C*
|    C                     ENDIF                            SIUPC<>0
|    C                     ENDIF                            *IN99
|    C                     ENDIF                            STCOMP
|    C*
GXF  C                     ENDSR
     C****************************************************************
GXF10C*================================================================
|    C           LEADSR    BEGSR
|    C*================================================================
|     *
|    C           SPOSTR    CHAINRTBLSTR              98
|    C           *IN98     IFEQ *OFF
|    C                     Z-ADDSTCOMP    KYCO#
|    C                     ENDIF
|     *
|    C                     Z-ADDINUMBR    KYSK#
|     *
|    C           KEYLNI    CHAINRLNITEM              97
|     *
|    C           *IN97     IFEQ *OFF
|     *
|    C                     Z-ADDTODAY     KYCDT
|    C                     Z-ADDLNDIM     KYDI1
|    C                     Z-ADDLNFOB     KYFO1
|    C                     Z-ADDLNDIM     KYDI2
|    C                     Z-ADDLNFOB     KYFO2
|     *
|    C           KEYFR1    SETGTFTBLFRCP
|    C           KEYFR2    REDPEFTBLFRCP                 96
|     *
|    C           *IN96     IFEQ *OFF
|    C                     SELEC
|    C           KYCO#     WHEQ 1
|    C           FRUSLD    IFGT LEAD
|    C                     Z-ADDFRUSLD    LEAD
|    C                     ENDIF
|    C           KYCO#     WHEQ 2
|    C           FRCALD    IFGT LEAD
|    C                     Z-ADDFRCALD    LEAD
|    C                     ENDIF
|    C                     ENDSL
|    C           KEYFR2    REDPEFTBLFRCP                 96
|    C                     ENDIF
IMPRTC* Calculate total CM
  |  C           LNLEN     MULT LNWID     TOTCUB  94
  |  C                     MULT LNHGT     TOTCUB
  |  C                     DIV  1728      TOTCUB    H
  |  C           LNQTY     IFNE *ZERO
  |  C           TOTCUB    DIV  LNQTY     TOTCF  125H
IMPRTC                     ELSE
  |  C                     Z-ADD*ZERO     TOTCF
  |  C                     ENDIF
     C                     MULT POMQTY    TOTCF     H
     C                     ADD  TOTCF     TOTCM  125H
IMPRTC                     ENDIF
|     *
|    C                     ENDSR
|    C*================================================================
|    C           MSGSDT    BEGSR
|    C*================================================================
|     *
|    C                     MOVE *ON       *IN29
|    C                     MOVELIMFOBD    FOBDTE
|    C                     MOVELLEAD      LEADC
|    C           FLD1      CAT  LEADC:1   TEMP1  40
|    C           TEMP1     CAT  FLD2:1    TEMP2  64
|    C           TEMP2     CAT  FOBM:1    TEMP3  67
|    C           TEMP3     CAT  '/'       TEMP4  68
|    C           TEMP4     CAT  FOBD      TEMP5  70
|    C           TEMP5     CAT  '/'       TEMP6  71
|    C           TEMP6     CAT  FOBCY     ERROR     P
|     *
|    C                     ENDSR
|    C*================================================================
|    C           GETFOB    BEGSR
|    C*================================================================
|     *
|    C                     Z-ADD*ZERO     PMEDD
|    C                     Z-ADD*ZERO     PMED
|     *
|    C           LEAD      MULT -1        PMLEAD  60
|    C                     Z-ADDSOSDAT    PMSDAT  80
|    C                     Z-ADD0         PMEDAT  80
|    C                     Z-ADD0         PMDIFF  60
|    C                     Z-ADD0         PMNOFM  40
|    C                     MOVEL'MDY'     PMFORM  3
|    C                     CALL 'DATE02'
|    C                     PARM           PMSDAT
|    C                     PARM           PMEDAT
|    C                     PARM           PMDIFF
|    C                     PARM           PMNOFM
|    C                     PARM           PMLEAD
|    C                     PARM           PMFORM
|    C           PMEDAT    IFNE 0
|    C                     Z-ADDPMEDAT    PMEDD
|    C                     Z-ADDCCYY1     CCYY2
|    C                     Z-ADDMM1       MM2
|    C                     Z-ADDDD1       DD2
|    C                     MOVE PMED      IMFOBD
     C**
40309C                     EXSR SUNFOB
     C**
|    C                     ENDIF
|     *
GXF10C                     ENDSR
|    C*================================================================
|    C           GETLD     BEGSR
|    C*================================================================
|     *
|    C                     Z-ADD*ZERO     LEAD
IMPRTC                     Z-ADD*ZERO     TOTCM
|    C                     Z-ADDSVNDR#    KYVN#
|    C                     MOVELSPOTYP    KYPOT
|    C                     Z-ADDSPONUM    KYPO#
|    C                     Z-ADDPOSTOR    KYST#
|    C           DTLZ0K    CHAINDTLZ0                99
|    C           *IN99     DOWEQ*OFF
AXT26C           POMQTY    IFNE *ZERO
|    C                     Z-ADDPOLOC     SPOSTR
|    C                     EXSR LEADSR
AXT26C                     ENDIF
|    C           DTLZ0K    READEDTLZ0                    99
|    C                     ENDDO
|     *
|    C                     ENDSR
|    C*================================================================
|    C           REDIMP    BEGSR
|    C*================================================================
|     *
|    C           POIMP     CHAINRPOMIMP              49
|     *
|    C                     ENDSR
|    C*================================================================
|    C           CHKSKU    BEGSR
|    C*================================================================
|    C*
|    C                     MOVE *OFF      *IN31
|    C           ZORA      IFEQ 'A'
|    C           POSTOR    CHAINRTBLSTR              98
|    C                     ELSE
|    C           SPOSTR    CHAINRTBLSTR              98
|    C                     ENDIF
|     *
|    C           *IN98     IFEQ *OFF
|    C                     Z-ADDSTCOMP    KYCO#
|    C                     ENDIF
|    C                     Z-ADDINUMBR    KYSK#
|    C           KEYLNI    CHAINRLNITEM              31
AXT10C           *IN31     IFEQ *OFF
AXT10C           LNCOST    ANDEQ*ZERO
AXT10C                     MOVE *ON       *IN31
AXT10C                     ENDIF
|    C*
|    C                     ENDSR
GXF10C*================================================================
12171C*   Find the Beginning of Period which Ship Date falls into
  |  C*****************************************************************
  |  C           SETPER    BEGSR
  |  C*
  |  C           POSDAT    CHAINDATECL               99
  |  C*
  |  C                     Z-ADD0         CALDTE
  |  C           *IN99     IFEQ *OFF
  |  C           CALKEY    CHAINRINVCL               99
  |  C                     Z-ADDDATBAK    CALDTE
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Override Ship Date entering Password
  |  C*****************************************************************
  |  C           OVRDTE    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           *IN45     DOWEQ*OFF
  |  C                     MOVE *BLANKS   PWSCRN
AXT11C                     MOVE *OFF      *IN47
  |  C                     EXFMTW70305
  |  C                     MOVE *BLANKS   PWERR
  |  C*
  |  C           *INKL     IFEQ *ON
  |  C                     MOVE *BLANKS   ERROR
  |  C                     MOVE *OFF      *IN46
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C           PWSCRN    IFNE PASWRD
  |  C                     MOVELERR,36    PWERR
  |  C                     ELSE
  |  C                     MOVE *ON       *INKC
  |  C                     MOVE *ON       *IN47
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
12171C*****************************************************************
30728C*   Change Cost by SKU
  |  C*****************************************************************
  |  C           CHGCST    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     EXSR CLRSB4                     Clear Subfl4
  |  C                     EXSR SETUP4                     Setup Subfl4
  |  C*
  |  C           RRN4      IFEQ *ZEROS
  |  C                     MOVELERR,40    ERROR     P
  |  C                     MOVE '0'       *IN40
  |  C                     MOVE '0'       *IN57
  |  C                     ENDIF
  |  C*
  |  C           *IN40     DOWEQ*ON
  |  C                     WRITEFOOTER
  |  C                     EXFMTSFCTL4
  |  C*
  |  C           *INKA     IFEQ *ON
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     EXSR CHKCST
  |  C*
  |  C           *INKC     IFEQ *ON
40308C           ERROR     ANDEQ*BLANKS
  |  C                     EXSR UPCOST
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Clear Sub file SFCTL4
  |  C*****************************************************************
  |  C           CLRSB4    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD0         RRN4    40
  |  C                     SETON                     60
  |  C                     WRITESFCTL4
  |  C                     SETOF                     406061
40308C                     SETOF                     414257
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Load  Subfile SFDTA4
  |  C*****************************************************************
  |  C           SETUP4    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           POMKEY    SETLLPODTL
  |  C           POMKEY    READEPODTL               N    40
  |  C                     Z-ADDINUMBR    SAVSKU
  |  C                     Z-ADDIUPC      SAVUPC
  |  C                     Z-ADD1         SFLPOS
  |  C                     Z-ADD*ZEROS    SUNITS
  |  C*
  |  C           *IN40     DOWEQ*OFF
  |  C*
  |  C           SAVSKU    IFNE INUMBR
  |  C           SURETL    ANDNE0
  |  C                     EXSR WTRSB4
  |  C                     ENDIF
  |  C*
  |  C           POLOC     LOKUPSTR                      99
  |  C*
  |  C           *IN99     IFEQ *ON
  |  C                     ADD  POMQTY    SUNITS
  |  C                     Z-ADDPOMRET    SURETL
  |  C                     Z-ADDPOMCST    SUCOST
  |  C                     Z-ADDINUMBR    SAVSKU
  |  C                     Z-ADDIUPC      SAVUPC
  |  C                     ENDIF
  |  C*
  |  C           POMKEY    READEPODTL               N    40
  |  C                     ENDDO
  |  C*
  |  C           SURETL    IFGT *ZEROS
  |  C                     EXSR WTRSB4
  |  C                     SETON                     61
  |  C                     Z-ADDRRN4      SVRRN4
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Write Sub file SFDTA4
  |  C*****************************************************************
  |  C*
  |  C           WTRSB4    BEGSR
  |  C*
  |  C                     MOVE *BLANKS   ISTYLE
  |  C                     MOVE SAVSKU    SSKU#
  |  C                     MOVE SAVUPC    SUPC
  |  C                     Z-ADDINUMBR    SAVNUM
  |  C                     Z-ADDSUCOST    SAVCST
  |  C           SAVSKU    CHAINRINVMST              99
  |  C                     Z-ADDSAVNUM    INUMBR
  |  C                     MOVELISTYLE    SDESC
  |  C                     ADD  1         RRN4
  |  C*
  |  C           SUNITS    IFEQ 0
  |  C                     SETON                     42
  |  C                     ENDIF
  |  C*
  |  C                     WRITESFDTA4
  |  C                     SETOF                     42
  |  C*
  |  C                     Z-ADD*ZEROS    SUNITS
  |  C                     Z-ADD*ZEROS    SURETL
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Check  Cost Entries
  |  C*****************************************************************
  |  C*
  |  C           CHKCST    BEGSR
  |  C*
  |  C                     MOVEL*BLANKS   ERROR     P
  |  C*
  |  C           1         DO   SVRRN4    X
  |  C           X         CHAINSFDTA4               99
  |  C*
  |  C           SUCOST    IFNE SAVCST
  |  C*
  |  C           SUCOST    IFGT SURETL
  |  C                     MOVE '1'       *IN41
  |  C                     Z-ADDRRN4      SFLPOS
  |  C                     MOVELERR,38    ERROR     P
  |  C                     UPDATSFDTA4
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C           SUCOST    IFEQ 0
  |  C                     MOVE '1'       *IN41
  |  C                     Z-ADDRRN4      SFLPOS
  |  C                     MOVELERR,39    ERROR     P
  |  C                     UPDATSFDTA4
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     ENDIF
  |  C*
40308C           SUNITS    IFEQ 0
  |  C                     MOVE '1'       *IN42
40308C                     ENDIF
  |  C*
  |  C                     MOVE '0'       *IN41
  |  C                     UPDATSFDTA4
  |  C                     MOVE '0'       *IN42
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Update Subfile
  |  C*****************************************************************
  |  C           UPCOST    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           1         DO   SVRRN4    U
  |  C           U         CHAINSFDTA4               99
  |  C*
  |  C           SUCOST    IFNE SAVCST
  |  C                     EXSR GETSTR
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Get Store Array
  |  C*****************************************************************
  |  C*
  |  C           GETSTR    BEGSR
  |  C*
RB06 C*****      1         DO   500       X
RB06 C           1         DO   550       X
  |  C*
  |  C           STR,X     IFEQ 0
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     Z-ADDSTR,X     STORE
  |  C                     SETOF                     44
  |  C                     EXSR GETDTL
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Get Pomdtl records
  |  C*****************************************************************
  |  C           GETDTL    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD0         RETTOT
  |  C                     Z-ADD0         CSTTOT
  |  C                     Z-ADD0         UNTTOT
  |  C                     Z-ADD0         RETTLH           RETL POMHST
  |  C                     Z-ADD0         CSTTLH           COST POMHST
  |  C                     Z-ADD0         UNTTLH           UNTS POMHST
  |  C*
  |  C           PS2KEY    SETLLRPOMDTL
  |  C           PS2KEY    READERPOMDTL                  40
  |  C*
  |  C           *IN40     DOWEQ*OFF
40308C*
  |  C           ZORA      IFEQ 'U'
  |  C                     Z-ADDPOMQTY    SAVQTY  70
  |  C*
  |  C           SSKU#     IFEQ INUMBR
  |  C                     Z-ADDSSTRQ     POMQTY
  |  C                     ENDIF
  |  C                     ENDIF
40308C*
  |  C                     Z-ADDPOMCST    OLDCST
  |  C*
  |  C           SSKU#     IFEQ INUMBR
40308C           ZORA      ANDEQ'T'
  |  C                     Z-ADDSUCOST    POBCST
  |  C                     Z-ADDSUCOST    POMCST           Updte POMDTL
  |  C                     EXCPTUPCST                      POMCST only
  |  C                     ENDIF                           if same sku#
40308C*
  |  C           POMQTY    MULT POMRET    EXTNRT           CALC POMHDR
  |  C                     ADD  EXTNRT    RETTOT               RETAIL
  |  C*
  |  C           POMQTY    MULT POMCST    EXTNRT           CALC POMHDR
  |  C                     ADD  EXTNRT    CSTTOT               COST
  |  C*
  |  C                     ADD  POMQTY    UNTTOT           CALC POMHDR
  |  C*                                                        UNITS
  |  C           POMORG    MULT POMRET    EXTNRT           CALC POMHST
  |  C                     ADD  EXTNRT    RETTLH               RETAIL
  |  C*
  |  C           POMORG    MULT POMCST    EXTNRT           CALC POMHST
  |  C                     ADD  EXTNRT    CSTTLH               COST
  |  C*
  |  C                     ADD  POMORG    UNTTLH           CALC POMHST
  |  C*                                                        UNITS
  |  C           SNDFLG    IFEQ 'Y'
  |  C           POMQTY    ANDNE0
  |  C                     EXSR UPDEDI                     EDI703WD
  |  C                     ENDIF
  |  C*
  |  C           PS2KEY    READERPOMDTL                  40
  |  C                     ENDDO
  |  C*                                                    Updte POMDTL
  |  C                     EXSR UPDFLE                     POMHDR
  |  C*                                                    POMHST
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Update File   EDI703WD
  |  C*****************************************************************
  |  C*
  |  C           UPDEDI    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           EDIKEY    CHAINEDI703WD             98
  |  C*
  |  C           *IN98     IFEQ *ON                        Write
40308C*
  |  C           ZORA      IFEQ 'U'
  |  C                     Z-ADDSAVQTY    POMQTY
  |  C                     ENDIF
40308C*
  |  C                     SETON                     44
  |  C                     Z-ADDOLDCST    POMCST           EDI703WD
31031C                     Z-ADDPOMCST    EDICST           EDI703WD
  |  C                     WRITEREDI703D
  |  C                     ENDIF
  |  C*                                                    POMHST
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Update Files  POMHDR, POMDTL, POMHST
  |  C*****************************************************************
  |  C*
  |  C           UPDFLE    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           PS2KEY    CHAINRPOMHDR              98
  |  C*
  |  C           *IN98     IFEQ *OFF                       Upd POMHDR
  |  C                     Z-ADDRETTOT    PORETL
  |  C                     Z-ADDCSTTOT    POCOST
  |  C                     Z-ADDUNTTOT    POUNTS
  |  C                     Z-ADDTODAY     POLCHG
  |  C                     MOVELPROGRM    POMDBY
  |  C                     UPDATRPOMHDR
  |  C                     ENDIF
  |  C*
  |  C           PS2KEY    CHAINRHSTXXX              92
  |  C           PS2KEY    CHAINRPOMHDR             N98
  |  C*
  |  C                     Z-ADDRETTLH    POTRET
  |  C                     Z-ADDCSTTLH    POTCST
  |  C                     Z-ADDUNTTLH    POTUNT
  |  C*
  |  C           *IN98     IFEQ *OFF
  |  C           *IN92     IFEQ *OFF                       Upd POMHST
  |  C                     DELETRHSTXXX
  |  C                     ENDIF
  |  C*
  |  C                     WRITERHSTXXX
  |  C                     ENDIF
  |  C*
  |  C           SNDFLG    IFEQ 'Y'
  |  C           *IN44     ANDEQ*ON
  |  C*
  |  C           PS2KEY    CHAINREDI703H            N98
  |  C*
  |  C           *IN98     IFEQ *ON
  |  C           PS2KEY    CHAINPOMHDR              N98
  |  C                     MOVELUSER      POUSER
  |  C                     WRITEREDI703H
  |  C                     ENDIF
  |  C*
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
30728C*****************************************************************
10312C*   Write record to Exception work file for Exception report
  |  C*****************************************************************
  |  C           WRTEXC    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           EXCKEY    CHAINRPOEXCPT             76
  |  C*
  |  C                     MOVE POTYPE    XPOTYP
  |  C                     Z-ADDPODPT     XPODPT
  |  C                     Z-ADDSPONUM    XPONUM
  |  C                     Z-ADDPOSTOR    XPOSTR
  |  C                     Z-ADDPOVNUM    XPOVEN
  |  C*
  |  C           POEVEN    IFNE *BLANKS
  |  C                     MOVE POEVEN    XPOEVN
  |  C                     ELSE
  |  C                     MOVE POEVN2    XPOEVN
  |  C                     ENDIF
  |  C*
  |  C                     Z-ADDPORETL    XPORET
  |  C                     Z-ADDSAVPOS    XPRVDT
  |  C                     Z-ADDCHKDTE    XREVDT
  |  C                     Z-ADD*DATE     XCRTDT
  |  C                     Z-ADDYMNEW     XYRPDN
  |  C                     Z-ADDYMOLD     XYRPDO
  |  C  N76                UPDATRPOEXCPT
  |  C   76                WRITERPOEXCPT
  |  C*
  |  C                     ENDSR
  |  C*
|    C*================================================================
40309C           SUNFOB    BEGSR
|    C*================================================================
|     *
40309C           IMFOBD    CHAININVCAL               94
40309C           *IN94     IFEQ *OFF
40309C           DATDAY    ANDNE1
40309C           *IN94     DOWEQ*OFF
40309C           DATDAY    ANDNE1
40309C                     READPINVCAL                   94
40309C                     ENDDO
40309C           DATDAY    IFEQ 1
40309C                     Z-ADDDATBAK    IMFOBD
40309C                     ENDIF
40309C                     ENDIF
|     *
40309C                     ENDSR
10312C*****************************************************************
40308C*****************************************************************
  |  C*   Display Sku with Units; Select (X) to change Store Units
  |  C*****************************************************************
  |  C*
  |  C           SELUNT    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     MOVE '0'       *IN10
  |  C                     Z-ADD0         CNT2
  |  C*
  |  C           *IN10     DOWEQ*OFF
  |  C                     MOVEL*BLANKS   ERROR     P
  |  C                     EXSR CLRSB5                     Clear Subfl5
  |  C                     EXSR SETUP5                     Setup Subfl5
  |  C*
  |  C           RRN5      IFEQ *ZEROS
  |  C                     MOVELERR,40    ERROR     P
  |  C                     MOVE '0'       *IN40
  |  C                     MOVE '0'       *IN57
  |  C                     ENDIF
  |  C*
  |  C                     WRITEFOOTR5
  |  C                     EXFMTSFCTL5
  |  C*
  |  C           *INKA     IFEQ *ON
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C           1         DO   SVRRN5    S
  |  C           S         CHAINSFDTA5               99
  |  C*
  |  C           SSEL      IFEQ 'X'
  |  C                     EXSR DSPSTR
  |  C           S         CHAINSFDTA5               99
  |  C                     MOVE ' '       SSEL
  |  C  N99                UPDATSFDTA5
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     MOVE '0'       *IN80
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Clear Sub file SFCTL5
  |  C*****************************************************************
  |  C           CLRSB5    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD0         RRN5    40
  |  C                     SETON                     60
  |  C                     WRITESFCTL5
  |  C                     SETOF                     406061
  |  C                     SETOF                     414257
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Load  Subfile SFDTA6
  |  C*****************************************************************
  |  C           SETUP5    BEGSR
  |  C*****************************************************************
  |  C*
  |  C           POMKEY    SETLLPODTL
  |  C           POMKEY    READEPODTL               N    40
  |  C                     Z-ADDINUMBR    SAVSKU
  |  C                     Z-ADDIUPC      SAVUPC
  |  C                     Z-ADD1         SFLPOS
  |  C                     Z-ADD*ZEROS    SUNITS
  |  C*
  |  C           *IN40     DOWEQ*OFF
  |  C*
  |  C           SAVSKU    IFNE INUMBR
  |  C           SURETL    ANDNE*ZEROS
  |  C                     EXSR WRTSB5
  |  C                     SETON                     61
  |  C                     ENDIF
  |  C*
  |  C           POLOC     LOKUPSTR                      99
  |  C*
  |  C           *IN99     IFEQ *ON
  |  C                     ADD  POMQTY    SUNITS
  |  C                     Z-ADDPOMRET    SURETL
  |  C                     Z-ADDPOMCST    SUCOST
  |  C                     Z-ADDINUMBR    SAVSKU
  |  C                     Z-ADDIUPC      SAVUPC
  |  C                     ENDIF
  |  C*
  |  C           POMKEY    READEPODTL               N    40
  |  C                     ENDDO
  |  C*
  |  C           SURETL    IFGT *ZEROS
  |  C                     EXSR WRTSB5
  |  C                     SETON                     61
  |  C                     Z-ADDRRN5      SVRRN5
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Write Sub file SFDTA5
  |  C*****************************************************************
  |  C*
  |  C           WRTSB5    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     MOVE *BLANKS   ISTYLE
  |  C                     MOVE SAVSKU    SSKU#
  |  C                     MOVE SAVUPC    SUPC
  |  C                     Z-ADDINUMBR    SAVNUM
  |  C           SAVSKU    CHAINRINVMST              99
  |  C                     Z-ADDSAVNUM    INUMBR
  |  C                     MOVELISTYLE    SDESC5
  |  C*
  |  C           SUNITS    IFEQ 0
  |  C                     MOVE '1'       *IN60
  |  C                     ENDIF
  |  C*
  |  C                     ADD  1         RRN5
  |  C                     WRITESFDTA5
  |  C*
  |  C                     MOVE '0'       *IN60
  |  C                     Z-ADD*ZEROS    SUNITS
  |  C                     Z-ADD*ZEROS    SURETL
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Display Stores and Units to Change
  |  C*****************************************************************
  |  C*
  |  C           DSPSTR    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     EXSR CLRSB6                     Clear Subfl6
  |  C                     EXSR WRTSB6                     Write Subfl6
  |  C*
  |  C           *IN50     DOWEQ*OFF
  |  C           TOP6      TAG
  |  C                     Z-ADD0         STRCTL
  |  C                     WRITEFOOTR6
  |  C                     EXFMTSFCTL6
  |  C                     MOVE '0'       *IN43
  |  C                     MOVEL*BLANKS   ERROR     P
  |  C                     WRITEFOOTR6
  |  C*
  |  C           *INKA     IFEQ *ON
  |  C                     Z-ADD0         FILDWN
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     SELEC
  |  C           STRCTL    WHGT 0
  |  C           RRN6      ANDGT0
  |  C*
  |  C           1         DO   SVRRN6    X
  |  C           X         CHAINSFDTA6               99
  |  C*
  |  C           STRCTL    IFEQ SVLOC
  |  C           STRCTL    ORLT SVLOC
  |  C                     Z-ADDX         SFLPOS
  |  C                     GOTO TOP6
  |  C                     ENDIF
  |  C*
  |  C           SVRRN6    IFEQ X
  |  C                     Z-ADDRRN6      SFLPOS
  |  C                     GOTO TOP6
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C                     ENDSL
  |  C*
  |  C           *INKE     IFEQ *ON
  |  C                     EXSR CLRSB6                     Clear Subfl6
  |  C                     EXSR WRTSB6                     Write Subfl6
40308C*
  |  C           SAVPS     IFNE *ZEROS
  |  C                     Z-ADDSAVPS     SFLPOS
  |  C                     ELSE
  |  C                     Z-ADD1         SFLPOS
  |  C                     ENDIF
40308C*
  |  C                     GOTO TOP6
  |  C                     ENDIF
  |  C*
  |  C                     EXSR CHKUNT
  |  C*
  |  C           *IN78     IFEQ *ON
  |  C           *IN80     ANDEQ*OFF
  |  C                     EXSR OVRQTY
  |  C                     GOTO TOP6
  |  C                     ENDIF
  |  C*
  |  C           *INKC     IFEQ *ON
  |  C           ERROR     ANDEQ*BLANKS
  |  C                     EXSR UPUNIT
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C           CLRSB6    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD0         RRN6    40
  |  C                     SETON                     60
  |  C                     WRITESFCTL6
  |  C                     SETOF                     406061
  |  C                     SETOF                     414257
  |  C                     SETOF                     43
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Write Sub file SFDTA6
  |  C*****************************************************************
  |  C*
  |  C           WRTSB6    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD1         SFLPOS
  |  C           SKUKY2    SETLLPODTL
  |  C           SKUKY2    READEPODTL               N    40
  |  C           INUMBR    CHAININVMST              N99
  |  C*
  |  C           *IN40     DOWEQ*OFF
  |  C*
  |  C           POLOC     LOKUPSTR                      99
  |  C*
  |  C           *IN99     IFEQ *ON
  |  C                     Z-ADDPOLOC     SPOSTR
  |  C                     Z-ADDPOLOC     SVLOC
  |  C                     Z-ADDIUPC      SUPC
  |  C                     MOVELISTYLE    SDESC
  |  C                     Z-ADDPOMQTY    SVSTRQ
  |  C                     Z-ADDPOMQTY    SVSTR6
  |  C                     Z-ADDPOMQTY    SSTRQ
  |  C                     MOVE 'N'       SVQTY0
  |  C*
  |  C           POMQTY    IFEQ 0
  |  C                     MOVE '1'       *IN42
  |  C                     MOVE 'Y'       SVQTY0
  |  C                     ENDIF
  |  C*
  |  C                     ADD  1         RRN6
  |  C                     WRITESFDTA6
  |  C                     MOVE '0'       *IN42
  |  C                     ENDIF
  |  C*
  |  C           SKUKY2    READEPODTL               N    40
  |  C                     ENDDO
  |  C*
  |  C                     Z-ADD1         SFLPOS
  |  C                     MOVE '0'       *IN40
  |  C                     Z-ADDRRN6      SVRRN6
  |  C*
  |  C           RRN6      IFGT 0
  |  C                     SETON                     61
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Check  Unit Entries
  |  C*****************************************************************
  |  C*
  |  C           CHKUNT    BEGSR
  |  C*****************************************************************
  |  C*
40308C                     MOVE '0'       *IN75
  |  C                     MOVE '0'       *IN78
  |  C                     Z-ADD1         SFLPOS
  |  C           SUBKEY    CHAINRASNDET              97
  |  C*
  |  C           1         DO   SVRRN6    X
  |  C           X         CHAINSFDTA6               99
  |  C                     MOVE '0'       *IN78
  |  C*
  |  C           FILDWN    IFNE 0
  |  C           SVQTY0    ANDEQ'N'
  |  C                     Z-ADDFILDWN    SSTRQ
  |  C                     ENDIF
  |  C*
  |  C           SSTRQ     IFNE SVSTR6
40308C                     MOVE '1'       *IN75
40308C                     Z-ADDRRN6      SFLPOS
  |  C*
  |  C           SSTRQ     IFEQ 0
  |  C********             MOVE '1'       *IN78
  |  C*
  |  C           *IN97     IFEQ *OFF
  |  C                     MOVE '1'       *IN41
  |  C                     MOVE '1'       *IN43
  |  C                     MOVE '1'       *IN78
  |  C***********          MOVELERR,47    ERROR     P
  |  C***********          Z-ADDRRN6      SFLPOS
  |  C***********          UPDATSFDTA6
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C                     ENDIF
  |  C*
  |  C           SSKU#     CHAININVMST               99
  |  C                     CALL 'POM585'
  |  C                     PARM           ISTDPK
  |  C                     PARM SSTRQ     SPOQTY
  |  C                     PARM           IBYUM
  |  C                     PARM           ISLUM
  |  C                     PARM           NEWQTY
  |  C*
  |  C           NEWQTY    IFNE SPOQTY
  |  C                     Z-ADDNEWQTY    SSTRQ
40308C**********           Z-ADDSSTRQ     SVSTR6
  |  C                     ENDIF
  |  C*
40308C                     Z-ADDSSTRQ     SVSTR6
  |  C                     ENDIF
  |  C*
40308C           SVQTY0    IFEQ 'N'
  |  C                     MOVE '0'       *IN41
  |  C                     UPDATSFDTA6
40308C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
40308C           *IN75     IFEQ *OFF
  |  C           FILDWN    ORNE 0
  |  C*
  |  C           SAVPS     IFNE *ZEROS
  |  C                     Z-ADDSAVPS     SFLPOS
  |  C                     ELSE
  |  C                     Z-ADD1         SFLPOS
  |  C                     ENDIF
  |  C*
  |  C*****      SAVPS     CHAINSFDTA6               99
  |  C*****                UPDATSFDTA6
  |  C                     ENDIF
40308C*
  |  C                     Z-ADD0         FILDWN
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Update Files
  |  C*****************************************************************
  |  C           UPUNIT    BEGSR
  |  C*****************************************************************
  |  C*
  |  C                     Z-ADD0         CNT2    10
  |  C*
  |  C           1         DO   SVRRN6    U
  |  C           U         CHAINSFDTA6               99
  |  C*
  |  C           SSTRQ     IFNE SVSTRQ
  |  C                     Z-ADDSPOSTR    STORE
  |  C                     EXSR GETDTL
  |  C                     Z-ADDSUPC      UPC#
  |  C           UPCKEY    CHAINRPOMDTL              99
1025 C*
  |  C           *IN99     IFEQ *OFF
  |  C                     Z-ADDSSTRQ     POMQTY           Updte POMDTL
  |  C           POMQTY    SUB  SVSTRQ    DIFQTY
  |  C                     ADD  DIFQTY    POMORG
  |  C*
  |  C           POMORG    IFLT 0
  |  C                     Z-ADD*ZEROS    POMORG
  |  C                     ENDIF
1025 C*
  |  C                     EXCPTUPUNT                      POMQTY only
  |  C                     ENDIF
  |  C*
  |  C                     ENDIF
1025 C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
  |  C*****************************************************************
  |  C*   Override quantities
  |  C*
  |  C*****************************************************************
  |  C           OVRQTY    BEGSR
  |  C*
  |  C*****************************************************************
  |  C*
  |  C                     MOVE *OFF      *IN80
  |  C*
  |  C           *IN80     DOWEQ*OFF
  |  C                     EXFMTW70307
  |  C                     MOVE *BLANKS   PWERR2
  |  C*
  |  C           *INKL     IFEQ *ON
  |  C                     EXSR CLRSB6                     Clear Subfl6
  |  C                     EXSR WRTSB6                     Write Subfl6
  |  C                     MOVELERR,46    ERROR
  |  C                     LEAVE
  |  C                     ENDIF
  |  C*
  |  C           PWSSTR    IFEQ PASSTR
  |  C                     MOVE *ON       *IN80
  |  C                     LEAVE
  |  C                     ELSE
  |  C                     MOVELERR,41    PWERR2
  |  C                     ENDIF
  |  C*
  |  C                     ENDDO
  |  C*
  |  C                     ENDSR
  |  C*
40308C*****************************************************************
  |  C*
  |  C*****************************************************************
  |  C*   Override quantities
  |  C*
  |  C*****************************************************************
  |  C           ALLSTR    BEGSR
  |  C*****************************************************************
  |  C*
  |  C*  SELECT STORES TO CHANGE AS A GROUP
  |  C*
  |  C                     Z-ADD0         X
  |  C*
RB06 C****       X         DOWLT500
RB06 C           X         DOWLT550
  |  C                     ADD  1         X
  |  C                     Z-ADD0         STR,X
  |  C                     ENDDO
  |  C*
  |  C                     Z-ADD0         X
  |  C                     MOVE '0'       *IN57
  |  C*
  |  C           *IN57     DOWEQ'0'
  |  C           POSTAT    LOKUPSTAT                     77STATUS
  |  C           POSTOR    CHAINRTBLSTR              99
  |  C*
  |  C           *IN77     IFEQ '1'
  |  C           *IN99     ANDEQ'0'
  |  C           STEDAT    ANDEQ*ZEROS
  |  C*
  |  C           *IN77     OREQ '1'
  |  C           *IN99     ANDEQ'0'
  |  C           STEDAT    ANDGTTODAY
  |  C*
  |  C                     ADD  1         X
  |  C                     Z-ADDPOSTOR    STR,X
  |  C                     ENDIF
  |  C*
  |  C           STRKEY    SETGTRPOMHDR
  |  C           SUBKEY    READERPOMHDR                  57
  |  C                     ENDDO
  |  C*
  |  C           X         IFEQ 0                          No writes to subfile
  |  C                     MOVELERR,27    MSG
  |  C                     SETON                     2021
  |  C                     GOTO SCR1
  |  C                     ENDIF
  |  C*
  |  C                     ENDSR
  |  C*
40308C*****************************************************************
     C*
     ORPOMDTL E                RELDTL
     ORPOMHDR E                RELHDR
8032 ORPOMHST E                #UPHST
8032 O                         POEVEN
8032 O                         POEVN2
GXF10ORPOMIMP E                FOB
|    O                         IMFOBD
GXF10O                         IMLCHG
IMPRTO                         IMTCM
30728ORPOMDTL E                UPCST
  |  O                         POMCST
30728O                         POBCST
40308ORPOMDTL E                UPUNT
40308O                         POMQTY
1025 O                         POMORG
** ERR *****************************************************
               P. O. Number cannot be zeros.                 01
                 P. O. Type is not valid.                    02
             Selection does not exist on file.               03
                   Store does not exist.                     04
Cmd 01 will not process changes-press Cmd 01 again to exit.  05
                     Date is not valid.                      06
      UPC Number is not on file, or not type "N"             07
            UPC does not match vendor/department             08
               UPC already exists on this P.O.               09
     Request denied.  Current page does not have any data.   10
             Date cannot be less than today's date.          11
         Ship date cannot be less than the order date.       12
      Request denied.  This is the first page of the P.O.    13
     Cannot accept, must process all pages of the P.O.       14
                 This is a Discontinued item                 15
                Select Stores for Adding UPCs                16
                Select Stores for Zeroing UPCs               17
             Select Stores for Closing Revisions             18
        Must Enter a Store# or a Group Selection Code        19
               Select Stores for New Ship Date               20
             Revision not Allowed for Status Code            21
          Revision not Allowed for Special Order P.O.        22
          Ship Date is over 1 year into the future.          23
               Select Stores for New Event Codes             24
Selected P.O. had been Revised by            Cmd11 to cont.  25
Selected P.O. had been Revised by            Select next P.O.26
       None of the stores for this P.O. may be changed       27
             Revision not Allowed EDI not processed yet      28
             Revision not Allowed P.O. had been received     29
        No records found with non-zero UPC quantity          30
  HTS code does not exist.  You can not select this SKU      31
    ASN exists for this UPC, quantity cannot be zeroed out   32
      Option is not valid, enter 'Z' to zero out quantity    33
      This is not an Import Sku.  You can not add this UPC   34
Ship Date falls into a previous month;  Cmd 08 to Override   35
Password is incorrect; please enter again                    36
Function is not valid for a pre-post order                   37
Unit Cost entered is greater than Unit Retail Cost           38
Unit Cost entered can not be zero                            39
No Open quantities exist for Po#                             40
Invalid password entered. Please reenter.                    41
P.O. is an Ad P.O. Cannot change without valid password.     42
                                                             43
Store Units Adjusted because of Sku Case Pack                44
                                                             45
Cannot override quantities unless password was entered.      46
                                                             47
