      ***********************************************************
      * PROGRAM NAME:  RPL055                                   *
      * TITLE       :  CREAT WORK FILE FOR RRE-DISTRIBUTE ORDER *
      * AUTHOR      :  *REDACTED*                               *
      * START DATE  :  05/04/95                                 *
      * REQ# 9452 KXS USER DOES NOT WANT PRINT.                 *
     F* 2000-01-27  JXB      #9782 CANADIAN VENDOR US CURRENCY LOGIC *
     F*
     F* 2000-03-27  GXF      #9491 RECOMPILE DUE TO CHANGES IN THE
     F*                            INVVEN FILE
      ***********************************************************
      * MODIFICATION LOGS                                       *
      *
      *
     F* 2000-06-05  JXB  SR#10528  WRITE TO AUDIT TRAIL FILE RPLAUDPF
     F* AND DELETE SKU/STORE LEFT IN RPLORD FILE.  SCHEDULE RUN
     F* PROCESS MULTI TIMES FOR SKU/STORE
     F* 2000-07-05  JXB  SR#10700  DETA DECIMAL ERRORS IN GETHTS
     F* 2001-04-10  RXB     10820  RECOMPILE DUE TO CHANGES IN THE
     F**                           RPLOWK FILE
     F* 06/15/01   RXB   RXB061401 CANADA POMDSQ PROBLEM, INCORRECT
     F*                            WAREHOUSE BEING PLACED IN WORK FILE.
     F* 08/15/01   RXB   RXB062001 DISABLE N1 OVERRIDE FOR DIRECT SHIP*
     F**                    ORDERS WHEN WEST COAST STORE OR COMPANY 2 *
     F** REMOVED 62001 FIX WILL BE DONE IN ANOTHER PGM. RXB 12/10/01
     F* 11/12/01  RXB IMPORTII     ADD FILE DSTCNT. FOR ALLOCATON CHECK
     F**                         DSTCNT.DSITYP IF EQ "I" MOVE TO RPLOWK.
     F**                         FOR REPLENISHMENT, CHECK RPLORD.IDISTM
     F**                           IF "6","7",OR"8" MOVE "I" TO RPLOWK.
     F*
     F* 2002/03/27    STONE
     F*JEFF FLAKER     CHANGED FIELD NAME IN RPLAUDPFED                .
     F**                FROM ISTORE TO EDSSTR
     F**
     F* 2002/04/30    STONE
     F**REDACTED*      FILE CHANGE RPL254WA                            .
     F**
     F** 05/31/2002  WXS STONE  STORE NUMBER EXPANSION. FILE RPLOWK
     F**               FIELDS ISTORE, STRWHS --> 4,0
     F**
     F** 07/09/2002  WXS STONE  STORE NUMBER EXPANSION. FINAL PHASE
     F* 02/11/03 *REDACTED* WXS030210B ENABLE N1 OVERRIDE FOR DIRECT SHIP
     F**                    ORDERS WHEN WEST COAST STORE              *
     F* 04/15/03 JXJ      ADDED LOGIC FOR 4TH DC
      *  WXS030722B WXS 07/29/03   Allow users to force creation of
      *                            1070 orders.
     F**
     F** WXS030811A WXS 10/21/03 4TH DC. WEST COAST SKU LOGIC.
     F*****************************************************************
      *   DATE MODIFIED.:  12/22/2003                                |*
      *   S. R. NUMBER..:  WXS031218B                                |*
      *   PROGRAMMER....:  *REDACTED*                                 |*
      *   DESCRIPTION...:  REMOVAL OF 4TH DC. STILL SHIP W/COAST VEND|*
      *                    PRODUCTS FOR W/COAST STORES TO 4TH DC.    |*
     F*****************************************************************
      *   DATE MODIFIED.:  01/24/2005                                |*
      *   S. R. NUMBER..:  WXS050124A                                |*
      *   PROGRAMMER....:  *REDACTED*                                 |*
      *   DESCRIPTION...:  FLIP BACK STORES TO 1070. ALWAYS CREATE   |*
      *                    1070 PURCHASE ORDER FOR 1070 STORES.      |*
     F*****************************************************************
      *   DATE MODIFIED.:  03/02/2005                                |*
      *   S. R. NUMBER..:  WXS050222A                                |*
      *   PROGRAMMER....:  *REDACTED*                                 |*
      *   DESCRIPTION...:  ADDITION OF PREPAID VENDOR FILE.  TO BE   |*
      *                    USED AS WEST COAST VENDOR FILE IS. ALSO   |*
      *                    ALWAYS CREATE 1070 ORDER FOR IMPORTS.     |*
      *---------------------------------------------------------*
      *
     FRPLORDL8UF  E           K        DISK
     FRPLSML  UF  E           K        DISK
     FRPLSRD  UF  E           K        DISK
     FRPLSRH  UF  E           K        DISK
     FINVUPCZ1IF  E           K        DISK
     FINVMST  IF  E           K        DISK
     FOPTIONS IF  E           K        DISK                           UC
STONEFRPLOWK  O   E                    DISK
STONEFRPL254WAO   E                    DISK
9782 FINVVENL3IF  E           K        DISK
9782 FAPSUPP  IF  E           K        DISK
9782 FTBLSTR  IF  E           K        DISK
10528FLNTOPT  IF  E           K        DISK                           UC
9452 F*EPORT  O   F     132     OF     PRINTER                        UC
62001FPOCBWVNPIF  E           K        DISK
50222FPOCBWVPPIF  E           K        DISK
62001FPOCBWCSPIF  E           K        DISK
30811FPOCSKUPFIF  E           K        DISK
30811FPOCSTRPFIF  E           K        DISK
IMPORFDSTCNT  IF  E           K        DISK
      ***********************************************************
     E                    DPD        10  1               DIST METH/P.O.
10528E                    CCD        10  1               STATUS CODE
GXF  E                    DST        10  1
      ***********************************************************
9782 IRRPLSRD
9782 I              ASNUM                           VNUM1
9782 I**
9782 IRINVMST
9782 I              ASNUM                           VNUM2
9782 I**
9782 IRRPLSML
9782 I              ASNUM                           VNUM3
IMPORI**
IMPORIRDSTCNT
IMPORI              ASNUM                           VNUM4
IMPORI              INUMBR                          SKU#1
     I**
     I**          DS
     I**                                      1  130IUPC13
     I**                                      2   70IUPC1
     I**                                      8  130IUPC2
UPCEXI            DS
UPCEXI                                        1  150IUPC15
UPCEXI                                        2   90IUPC1
UPCEXI                                       10  150IUPC2
9782 IPARM3     EIDSGETALTED                    256
10528IPARM1     EIDSRPLAUDPFED                  256
10528I           SDS
10528I*           PROGRAM DATA STRUCTURE
10528I                                     *PROGRAM QPPGM
10528I                                     *PARMS   QPARMS                Number
      *
62001I            DS
62001I                                        1  30 STADD3
62001I                                       22  23 STATE
      *
      ***********************************************************
     C*
     C           *ENTRY    PLIST
     C                     PARM           INREQC  6
     C                     PARM           INITBY
10528C                     PARM           SHIPDT  8
IMPORC                     PARM           BATCH#  8
     C*
     C           REQKEY    KLIST
     C                     KFLD           INITBY
     C                     KFLD           XDISTM
     C                     KFLD           INREQ#
     C*
     C           UPCKEY    KLIST
     C                     KFLD           INUMBR
     C                     KFLD           TYPEN
     C*
     C           SMLKEY    KLIST
     C                     KFLD           RPOINT
     C                     KFLD           INREQ#
     C                     KFLD           IDEPT
     C                     KFLD           ASNUM
STONEC                     KFLD           ISTORE
     C*
     C           SM2KEY    KLIST
     C                     KFLD           RPOINT
     C                     KFLD           INREQ#
     C**
9782 C           VENKEY    KLIST
9782 C                     KFLD           STCOMP
9782 C                     KFLD           AVSTOR
9782 C                     KFLD           INUMBR
      *
62001C           DPTVEN    KLIST
62001C                     KFLD           IDEPT
62001C                     KFLD           ASNUM
     C*
IMPORC           DSTKEY    KLIST
IMPORC                     KFLD           BATCH#
IMPORC                     KFLD           ASNUM
IMPORC                     KFLD           INUMBR
     C*
     C           *LIKE     DEFN IUPCCD    TYPEN
     C           *LIKE     DEFN INUMBR    SAVSKU
     C           *LIKE     DEFN REQNUM    INREQ#
     C           *LIKE     DEFN RPOINT    INITBY
     C           *LIKE     DEFN IDISTM    XDISTM
     C           *LIKE     DEFN IDISTM    HDISTM
10528C           *LIKE     DEFN STRNUM    WKSTOR
10528C           *LIKE     DEFN INUMBR    WKSKU#
10528C           *LIKE     DEFN INUMBR    WKSKU
31218C           *LIKE     DEFN CTLQNV    WHSQNV
50124C           *LIKE     DEFN CTLQNV    WHSQN1
      *
     C                     MOVE INREQC    INREQ#
     C                     MOVE 'N'       RPTOPN  1
     C                     MOVE 'Y'       FST     1
     C                     MOVE 'N'       TYPEN
     C                     TIME           TIMEX   60
     C                     OPEN OPTIONS
      *
     C           0033      CHAINOPTIONS              99
     C                     MOVEACTLQAL    DPD
     C**
     C*          7501      CHAINOPTIONS              99    VAT INCLUSIVE Y/N
     C* N99                MOVE CTLQST    VATGMI  1
     C**
     C                     CLOSEOPTIONS
      *
7822 C                     OPEN LNTOPT
10528C           0027      CHAINLNTOPT               99
10528C                     MOVEACTLQAL    CCD
10528C**
GXF  C           1001      CHAINRLNTOPT              30
GXF  C                     MOVEACTLQAL    DST              IMPORT DISTRIBUT.
10528C**
31218C           1070      CHAINRLNTOPT              30
31218C                     Z-ADDCTLQNV    WHSQNV                       IBUT.
31218C           1071      CHAINRLNTOPT              30
31218C                     Z-ADDCTLQNV    WHSQN1                       IBUT.
31218C                     CLOSELNTOPT
      *
30722C           QPARMS    IFNE 4
30722C           *NAMVAR   DEFN CRT1070   LD1070  1
30722C                     IN   LD1070
30722C                     MOVELLD1070    WC1070  1
30722C                     ENDIF
     C**
     C*================================================================
     C*    FOR EACH DIST. METHOD, READ ALL RPLORD RECORDS FOR REQ. #'S
     C*
B001 C           1         DO   10        D       20
     C                     MOVE DPD,D     XDISTM
B002 C           XDISTM    IFNE *BLANK
     C*
     C                     Z-ADD0         SAVSKU
     C*
     C           REQKEY    SETLLRPLORDL8
     C           REQKEY    READERPLORDL8                 55
B003 C           *IN55     DOWEQ'0'
7822 C                     MOVELIDISTM    HDISTM           =SAVE
7822 C                     Z-ADDRPOWHS    STRWHS
B004 C           RPOOVQ    IFNE 0
     C*
B005 C           INUMBR    IFNE SAVSKU
     C*
     C                     SETOF                         95
     C                     Z-ADD0         IUPC
     C           UPCKEY    CHAINRINVUPC              93
B006 C           *IN93     IFEQ '0'
     C**                   Z-ADDIUPC      IUPC13           GET UPC#
UPCEXC                     Z-ADDIUPC      IUPC15           GET UPC#
     C*
     C                     Z-ADD0         ISCOLR
     C                     Z-ADD0         ISSIZE
     C                     MOVE *BLANKS   ISTYL#
     C           INUMBR    CHAINRINVMST              94    GET STY# SIZE COLOR
B007 C           *IN94     IFEQ *ON
B008 C           FST       IFEQ 'Y'
9452 C**                   OPEN REPORT
     C                     MOVE 'Y'       RPTOPN
     C                     MOVE 'N'       FST
9452+C***                  EXCPTHDG
E008 C                     END
     C                     SETON                     95
9452+C****                 EXCPTDTL
9452+C***OF                EXCPTHDG
X007 C                     ELSE
B008 C** 10528   IDSCCD    IFEQ 'D'
     C** 10528   IDSCCD    OREQ 'M'
10528C           IDSCCD    LOKUPCCD                      87
10528C           *IN87     IFEQ *ON                        FOUND
B009 C           FST       IFEQ 'Y'
9452 C***                  OPEN REPORT
     C                     MOVE 'Y'       RPTOPN
     C                     MOVE 'N'       FST
9452+C****                 EXCPTHDG
E009 C                     END
     C                     SETON                     95
9452 C***                  EXCPTDTL
9452+C** OF                EXCPTHDG
E008 C                     END                             IDSCCD
E007 C                     END                             *IN94 = 1
     C*
X006 C                     ELSE
B007 C           FST       IFEQ 'Y'
9452 C**                   OPEN REPORT
     C                     MOVE 'Y'       RPTOPN
     C                     MOVE 'N'       FST
9452 C****                 EXCPTHDG
E007 C                     END
9452 C***                  EXCPTDTL
9452 C***OF                EXCPTHDG
E006 C                     END                             *IN93 = 0
     C*
     C                     Z-ADDINUMBR    SAVSKU
E005 C                     END                             INUMBR NE SAVSKU
7822 C                     MOVELHDISTM    IDISTM
     C*
B005 C           *IN93     IFEQ '0'
     C           *IN95     ANDEQ'0'
     C*  CHECK IF IT IS SMALL ORDER STORE ( < 100 )
     C           SMLKEY    CHAINRRPLSML              90
B006 C           *IN90     IFEQ '1'
     C**
9692 C           ISTORE    CHAINTBLSTR               92
9692 C                     Z-ADDISTORE    AVSTOR
9692 C           VENKEY    SETLLINVVENL3                 91
9692 C           *IN91     IFEQ *OFF                       =NOT FOUND
9692 C                     Z-ADD*ZEROS    AVSTOR
9692 C           VENKEY    SETLLINVVENL3                 91
9692 C                     ENDIF
     C**
9692 C           *IN91     IFEQ *ON
9692 C                     Z-ADDINUMBR    AVSKU
9692 C                     Z-ADDISTORE    AVSTOR
9692 C**
9692 C                     CALL 'GETALT'
9692 C                     PARM           PARM3 256
9692 C**
9692 C           AVVNUM    IFNE *ZEROS                     ALT. VENDOR
9692 C           AVVND#    IFNE *BLANK
9692 C                     MOVE AVVND#    IVNDP#
9692 C                     ENDIF
9692 C                     Z-ADDAVVNUM    ASNUM
9692 C                     ENDIF
9692 C                     ENDIF
     C**
9469 C* BY PASS IF NOT ALLOWED IN CANADA
9641 C**
9641 C                     MOVE *BLANKS   PADESC
9641 C                     CALL 'LAWCMP'
9641 C                     PARM STCOMP    JDAVAL  30
9641 C                     PARM *ZEROS    COMNUM  40
9641 C                     PARM *BLANKS   CURCOD  5
9641 C                     PARM *BLANKS   GOODYN  1
9641 C                     PARM           LSTREC  2
9641 C                     PARM           PADESC 30
9641 C                     MOVELCURCOD    STRCUR  3
     C**
9782 C           AVCURC    IFEQ *BLANKS
9469 C           ASNUM     CHAINAPSUPP               92    GET COUNTRY
9782 C                     MOVE ASCURC    AVCURC
9782 C                     ENDIF
     C**
     C** if the company currency in invven file not equal to store
     C** company currency check if allowed in canada
9641 C                     CLEARHTSCDE
9782 C           AVCURC    IFNE STRCUR
10700C                     Z-ADDINUMBR    WKSKU
9641 C                     CALL 'GETHTS'
9641 C                     PARM           STCNTR
9641 C**10700              PARM           INUMBR
10700C                     PARM           WKSKU
9641 C                     PARM           HTSCDE 15
9641 C                     PARM           HTDUTY  63
9641 C           HTSCDE    IFEQ *BLANKS
9641 C                     GOTO ENDSKU
9641 C                     ENDIF
9641 C                     ENDIF
     C**
61401C           ISTORE    CHAINTBLSTR               92
     C**
IMPORC                     EXSR IMPORT
JXJ  C                     EXSR CHKWCS
     C**
30811C                     MOVEL' '       IEWTYP
30811C           INUMBR    CHAINPOCSKUPF             39
30811C           *IN39     IFEQ *OFF
30811C                     MOVEL'W'       IEWTYP
30811C                     ENDIF
     C**
     C                     WRITERRPLOWK
     C                     Z-ADDRPOOVQ    REALQT
     C                     ELSE
     C                     Z-ADD0         REALQT
E006 C                     END
     C                     ELSE
     C                     Z-ADD0         REALQT
E005 C                     END
E004 C                     END
     C*
7822 C                     MOVELHDISTM    IDISTM
     C                     WRITERRPL254A
9782 C           ENDSKU    TAG
     C**
     C                     DELETRRPLORD
     C*
10528C**  WRITE TO RPLAUDPF FOR AUDIT TRAID BY SKU/STORE
10528C**
     C**
10528C           RPSCHD    IFNE 'ZEROWHS'
10528C           RPSCHD    ANDNE'DISTRO'
10528C                     EXSR SRAUD                      SUGGESTED ORDER
10528C                     ENDIF
10528C**
     C           REQKEY    READERPLORDL8                 55
E003 C                     END                               DO  *IN55
E002 C                     END                               XDISTM NE BLANK
E001 C                     END                               DO  10
     C*
B001 C           RPTOPN    IFEQ 'Y'
9452+C***                  CLOSEREPORT
E001 C                     END
     C*
     C           SM2KEY    SETLLRRPLSML
     C           SM2KEY    READERRPLSML                  33
B001 C           *IN33     DOWEQ'0'
     C                     DELETRRPLSML
     C           SM2KEY    READERRPLSML                  33
E001 C                     END
     C*
     C           INREQ#    CHAINRRPLSRH              33
B001 C           *IN33     IFEQ '0'
B002 C           REQTYP    IFEQ 'S'
     C                     DELETRRPLSRH
     C*
     C           INREQ#    SETLLRRPLSRD
     C           INREQ#    READERRPLSRD                  33
B003 C           *IN33     DOWEQ'0'
     C                     DELETRRPLSRD
     C           INREQ#    READERRPLSRD                  33
E003 C                     END
E002 C                     END
E001 C                     END
     C*
     C                     MOVE '1'       *INLR
     C*
10528C**---------------------------------------------------------------
10528C**  WRITE TO AUDIT FILE AND DELETE RECORDS FOR SKU/STORE
10528C**---------------------------------------------------------------
10528C           SRAUD     BEGSR
10528C**
10528C           QPARMS    IFEQ 3
IMPORC           QPARMS    OREQ 4
10528C                     MOVE SHIPDT    SHPDAT
10528C           SHPDAT    MULT 10000.0001SHPDAT
10528C                     ENDIF
10528C**
10528C                     Z-ADDISTORE    WKSTOR
10528C                     Z-ADDINUMBR    WKSKU#
10528C                     Z-ADDRPOODQ    ORGQTY           =ORDERED QTY
10528C                     Z-ADDRPOOVQ    RELQTY           RELEASE QTY
STONEC                     Z-ADDISTORE    EDSSTR
10528C                     MOVEL'R'       RPFLAG
10528C                     CALL 'RPLAUD'
10528C                     PARM           PARM1 256
10528C                     PARM 'RPL055 ' PACALL 10
10528C**
10528C** IF ANY SKU/STORE RECORDS IS LEFT IN RPLORD DELETE
10528C**
10528C/EXEC SQL
10528C+ DELETE FROM RPLORD WHERE ISTORE=:WKSTOR AND
10528C+ INUMBR=:WKSKU#
10528C/END-EXEC
10528C                     ENDSR
62001C** -------------------------------------------------------------
62001C**  CHKWCS - CHECK TO SEE IF THIS IS A WEST COAST STORE
62001C** ------------------------------------------------------------
62001C           CHKWCS    BEGSR
      **
     C*
31218C* IF WEST COAST STORE - 1070 STRWHS, AND NOT A WCV- THEN WHS=990
50124C* NOW ALWAYS WRITE 1070 ORDER FOR 1070 STORES
31218C           STRWHS    IFEQ WHSQN1
31218C           DPTVEN    CHAINPOCBWVNP             39      N/F
50222C           DPTVEN    CHAINPOCBWVPP             36      N/F
31218C           INUMBR    CHAINPOCSKUPF             37
31218C           *IN39     IFEQ *OFF
31218C           *IN37     OREQ *OFF
50222C           *IN36     OREQ *OFF
50222C           IMPTYP    OREQ 'I'
31218C           STRNUM    CHAINPOCSTRPF             39
31218C           STATE     CHAINPOCBWCSP             37
31218C           *IN39     IFEQ *OFF
31218C           *IN37     OREQ *OFF
31218C                     Z-ADDWHSQNV    STRWHS
31218C                     ENDIF
31218C                     ENDIF
31218C                     ENDIF
62001C**
62001C                     ENDSR
10528C**
IMPORC** -------------------------------------------------------------
IMPORC**  IMPORT - CHECK TO IF IMPORT OR DOMESTIC
IMPORC** ------------------------------------------------------------
IMPORC           IMPORT    BEGSR
IMPORC**
IMPORC           QPARMS    IFEQ 4
IMPORC           DSTKEY    CHAINDSTCNT               85
IMPORC           *IN85     IFEQ *OFF
IMPORC           DSITYP    ANDEQ'I'
IMPORC                     MOVE DSITYP    IMPTYP
IMPORC                     ELSE
IMPORC                     MOVE 'D'       IMPTYP
IMPORC                     END
IMPORC                     ELSE
IMPORC*GXF       IDISTM    IFEQ '6'
IMPORC*|         IDISTM    OREQ '7'
IMPORC*GXF       IDISTM    OREQ '8'
GXF  C           IDISTM    LOKUPDST                      30
GXF  C           *IN30     IFEQ *ON
IMPORC                     MOVE 'I'       IMPTYP
IMPORC                     ELSE
IMPORC                     MOVE 'D'       IMPTYP
IMPORC                     END
IMPORC                     ENDIF
IMPORC**
IMPORC                     ENDSR
9452 O*REPORT  E  102           HDG
 +   O*                                  007 'RPL054A'
 +   O*                                  105 'Date-'
 +   O*                         UDATE Y  113
 +   O*                                  125 'Page -'
  +  O*                        PAGE  Z  130
  +  O*EPORT  E  2             HDG
  +  O*                                 105 'Time-'
  +  O*                        TIMEX    113 '  :  :  '
  +  O*                                  50 'Auto-Replenishment/P.O.'
  +  O*                                 +  1 ' System Exception Report'
  +  O*REPORT  E  1             HDG
  +  O*                                   38 'Request Number:'
  +  O*                         INREQ#  +  1
  +  O*REPORT  E  2             HDG
  +  O*                                   46 'SKU#'
  +  O*                                +  3 'Error Message'
  +  O*EPORT  E  1             DTL
  +  O*                        INUMBRZ   46
  +  O*               N95              +  3 'Invalid UPC number'
9452 O*                95              +  3 'Invalid SKU number'
