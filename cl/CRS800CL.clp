/*********************************************************************/
/*              *COMPANY*                                            */
/*********************************************************************/
/* DATE: 1/23/96                                                     */
/* AUTHOR: *REDACTED*  & PXP                                         */
/* SR# 5005                                                          */
/* SYSTEM: 4690 POS SYSTEM                                           */
/* DESCRIPTION: SETUP UPLOAD FOR TLOG CONVERSION FROM STORE SYSTEM   */
/*              TO ADD NEW COMP PRICE PROGRAM TO JOB STREAM          */
/* NOTE:                                                             */
/* ALL CHANGES AS PER LINDA LIN   ** TLOG EXPERT                     */
/*********************************************************************/
/** ******************************************************************/
/*        Modification Log                                           */
/* 4/19/96 LXL ADDED TLOG PRE PROCESS PROGRAM -- CRS100              */
/* 5/20/96 LXL ACCUMULTE POST VOID TRANSACTION - CRSPSV              */
/* 6/19/96 LXL USE MULTI MEMBER FOR CRSITLOG   - # 5788              */
/* 1996-07-18.5887.*REDACTED*.CAPTURE CASH REGISTER PICK-UP INFO        */
/*                         AND LOAD LOSS PREVENTION DATA BASE        */
/* 7/31/96 BXG 5919 -ADDED PROGRAM TO EXTRACT STORE RELEASE VERSION  */
/*                  -CHG RUN PRIORITY TO 25(KMS).                    */
/* 09/06/96 BXG 6035 -CHG FOR RLS 2.0 MULTI S/W LEVEL.               */
/* 10/04/96 RXR 6113 -CHG TO CPY CRSA/CRSUTLOG FILES *REPLACE NOT    */
/* 11/19/96 BXG 6225 -REPLACE RTL105 WITH RTL105B TO HANDLE NEW TRANS*/
/*                    LENGTH.                                        */
/* 04/21/97 PXP 6767 -IF STR LT 100 SKIP PROCESS                     */
/* 11/30/98 LXL 8096 -AVOID TO CLEAN UP INVENTORY TRASACTION IF      */
/*                    IT WAS RUN IN HALF WAY                         */
/* 04/26/99 PXP 8499 -ADD CALL TO CRS303 - UPDATE CSHBAR FILE        */
/* 10/25/99 PXP 8930 -EGC MODS                                       */
/* 01/18/00 SXI 9743 -NAVISTORE MODS                                 */
/* 12/21/00 JXF      -INSTITUTE FIX FOR DECIMAL DATA ERROR           */
/* 11/19/01 RXC      -ALCOBJ INVDISC - FILE LOCKING                  */
/* 12/17/01 GXB      -REMOVED FIXERROR PGM                           */
/* 03/27/02 SXI      -ADDED CALL FOR DM MARKDOWN ANALYSIS DETAIL     */
/* 05/31/02 STONE    EXPAND PARM ON CALL TO CRS303                   */
/* 07/12/02 PXP-STONECHANGE CL TO PASS 4 DIGIT STORE                 */
/* 11/04/02 LXL-21104 STOP CREATING INVDISC                          */
/*                    COMMENT OUT ALCOBJ INVDISC                     */
/* 11/14/02 PXP-      ADDED CHANGE TO COPY INVTRN 11,12,21,22 TO     */
/*                    A SEPARTE MEMBER FOR DOWNLOAD TO HARTE HANKS   */
/* 07/15/04 PXP-      ADDED CHANGE TO COPY INVTRN DEPT 14 SUB DEPT   */
/*                    114 TO MEMBER CUSTOMWINDOW                     */
/* 01/18/05 GXB-      RUN CRS301U /13 DIGITS UPC/  IF STORE # IS     */
/* SR# 40728          MARKED FOR THIS PROCESS                        */
/* 05/02/05 GXB-      ADDED '98' COUPON TYPE TO HARTE  HANKS MEMBER  */
/* SR# 50502          SELECTION                                      */
/*********************************************************************/
 BEGIN:      PGM        PARM(&LIBNAM)
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&LIBNAM) TYPE(*CHAR) LEN(10)
/* 6767 */   DCL        VAR(&STOREN) TYPE(*DEC) LEN(3 0)
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(3)
             DCL        VAR(&STR5) TYPE(*CHAR) LEN(5)
             DCL        VAR(&STR4) TYPE(*CHAR) LEN(4)
             DCL        VAR(&STR5#) TYPE(*DEC) LEN(5 0)
             DCL        VAR(&FPLU) TYPE(*CHAR) LEN(1)
             DCL        VAR(&FRMADR) TYPE(*CHAR) LEN(8)
             DCL        VAR(&DAYOFM) TYPE(*CHAR) LEN(2)
             DCL        VAR(&JOB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&VALRLS) TYPE(*CHAR) LEN(1) /*6035 */

             DCL        VAR(&MBR) TYPE(*CHAR) LEN(8)
             DCL        VAR(&MBR2) TYPE(*CHAR) LEN(10)

             DCL        VAR(&RLS) TYPE(*CHAR) LEN(3) /* 5919*/
             DCL        VAR(&RLS) TYPE(*CHAR) LEN(3) /* 5919*/
/* 8096 */   DCL        VAR(&RECORDS) TYPE(*DEC) LEN(11 0) VALUE(0)
             DCL        VAR(&NBRCURRCD) TYPE(*DEC) LEN(10 0)
/*40728*/    DCL        VAR(&FLAG1) TYPE(*CHAR) LEN(1)
/*40728*/    DCL        VAR(&FLAG2) TYPE(*CHAR) LEN(1)

             DCL        VAR(&STATUS) TYPE(*CHAR) LEN(10)
         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
         /*                                                          */
 /* 5919  START  */
             CHGJOB     RUNPTY(25)
 /* 5919  END    */

 /* Get job name to extract store number */
             RTVJOBA    JOB(&JOB)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
         /*----------------------------------------------------------*/
             RTVMBRD    FILE(&LIBNAM/SALOG) RTNMBR(&MBR2) +
                          NBRCURRCD(&NBRCURRCD)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(DLT_LIB))

             IF         COND(&NBRCURRCD = 0) THEN(GOTO CMDLBL(DLT_LIB))

/*      Extract store number & day for member name */
             CHGVAR     VAR(&STR5) VALUE(%SST(&JOB 5 5))
             CHGVAR     VAR(&STR4) VALUE(%SST(&JOB 6 4))
             CHGVAR     VAR(&STR5#) VALUE(&STR5)
             CHGVAR     VAR(&STORE) VALUE(%SST(&JOB 7 3))
             CHGVAR     VAR(&DAYOFM) VALUE(%SST(&MBR2 4 2))
             CHGVAR     VAR(&STOREN) VALUE(&STORE) /* 6767 */

             IF         COND(&STR5# *LT 10) THEN(GOTO +
                          CMDLBL(ENDJOB)) /* 6767 */
/*      Get the member name for files with extracted data */
             CHGVAR     VAR(&MBR) VALUE('C' *CAT &STR4 *CAT 'D' *CAT +
                          &DAYOFM)
/*********************************************************************/
/*          VERIFY IF ANY RECORD EXIST IN INVTRN     #8096           */
/*********************************************************************/
             CHKOBJ     OBJ(INVTRN) OBJTYPE(*FILE) MBR(&MBR)
             MONMSG     MSGID(CPF9815) EXEC(GOTO CMDLBL(ADDINV))
             CHKDBF     FILE(INVTRN) MBR(&MBR) NBRRCDS(&RECORDS)
             IF         COND(&RECORDS *GT 0) THEN(GOTO CMDLBL(ENDJOB))
/*********************************************************************/
/*          Setup INVTRN members and overrides            */
/*********************************************************************/

 ADDINV:     CALL       PGM(ADDMBR) PARM('INVTRN  ' &MBR)

             CLRPFM     FILE(INVTRN) MBR(&MBR)
             OVRDBF     FILE(INVTRN) MBR(&MBR) SECURE(*YES)
/*********************************************************************/
/* CONVERT CRS T-LOG STRIN TO NATIVE SALES/AUDIT FORMAT - LINDA LIN  */
/*********************************************************************/
/*  Copy TLOG files from stores to production files for processing  */
             CPYF       FROMFILE(&LIBNAM/SALOG) TOFILE(CRSATLOG) +
                          FROMMBR(&MBR2) TOMBR(&MBR) +
                          MBROPT(*REPLACE) FMTOPT(*NOCHK)

             CPYF       FROMFILE(&LIBNAM/SULOG) TOFILE(CRSUTLOG) +
                          FROMMBR(&MBR2) TOMBR(&MBR) +
                          MBROPT(*REPLACE) FMTOPT(*NOCHK)

/*********************************************************************/
/* GET FULL PLU FLAG FOR PRICE WORKFILE  SR# 5005                    */
/*********************************************************************/
   /*        CALL       PGM(ICL018) PARM(&STORE &FPLU)   */
             CALL       PGM(ICL018) PARM(&STR4  &FPLU)

/*********************************************************************/
/* RUN COMP PRICE PROGRAM FROM THE STORES.   SR# 5005                */
/*********************************************************************/

             IF         COND(&FPLU *EQ 'Y') THEN(CALL PGM(PC0520CL) +
                          PARM(&STR5 &MBR)) /* Comp Prices */

/* Override to correct member        */

             OVRDBF     FILE(CRSATLOG) TOFILE(*LIBL/CRSATLOG) MBR(&MBR)
             OVRDBF     FILE(CRSUTLOG) TOFILE(*LIBL/CRSUTLOG) MBR(&MBR)

/* Pre Process the TLOG file for post void   4/19/96 LXL */

             /*  CLRPFM CRSPSV  */
/*********************************************************************/
/*          Setup CRSITLOG members and overrides                     */
/*********************************************************************/

             CALL       PGM(ADDMBR) PARM('CRSITLOG' &MBR)
             CLRPFM     FILE(CRSITLOG) MBR(&MBR)
             OVRDBF     FILE(CRSITLOG) MBR(&MBR) SECURE(*YES)

/*********************************************************************/
/*          CALL STORE RELEASE PROGRAM                               */
/*********************************************************************/
    /*       CALL       PGM(CRSVRSCL) PARM(&STORE &RLS)    */
             CALL       PGM(CRSVRSCL) PARM(&STR4 &RLS)
             IF         COND(&RLS *EQ ' ') THEN(DO)
             CHGVAR     VAR(&RLS) VALUE('.0')
             CHGVAR     VAR(&VALRLS) VALUE('Y')
             ENDDO
/*********************************************************************/
/* CALL PRE-PROCESSING PROGRAM FOR TLOG - GETS RID OF POST-VOIDS     */
/* Convert TLOG To Sales Audit & Create INVTRN  */
/* DETERMINE WHICH PROGRAM WILL BE CALLED WITH CORRESPONDING VERSION */
/*********************************************************************/
             IF         COND(&RLS = '.0' *OR &RLS = '.2') THEN(DO)
/* 8930 */  OVRDBF     FILE(EGCTRN) TOFILE(EGCTRN) MBR(EGCTRN)

             CALL       PGM(CRS300) PARM(&STR5)
/*MXS011106*/
/*GXB11217   CALL       PGM(FIXERROR) /* 12/20/2000 fix for decimal +
                          data error */

/*40728*/
/* PROCESS UPC13 WHEN FLAG2 FIELD IN POSSTRPF FILE ='E'    */
             CALL       PGM(POS505RA) PARM(&STR4 &FLAG1 &FLAG2)
             IF         COND(&FLAG2 *EQ 'E')  THEN(DO)
             CALL       PGM(CRS301U) PARM(&STR5)
             ENDDO
             ELSE DO
             CALL       PGM(CRS301) PARM(&STR5)
             ENDDO

/*  8499   */
 /*STONE     CALL       PGM(CRS303) PARM(&STORE)      */
 /*STONE*/   CALL       PGM(CRS303) PARM(&STR5)
             CHGVAR     VAR(&VALRLS) VALUE('Y')
             ENDDO

       /*    IF         COND(&RLS *EQ '.0') THEN(DO) /* 5919 */
       /*    CALL       PGM(CRS100) PARM(&STR5) /* 5919 */
       /*    CALL       PGM(CRS101) PARM(&STR5) /* 5919 */
       /*    CHGVAR     VAR(&VALRLS) VALUE('Y') /* 6035 */
       /*    ENDDO      /* 5919 */

             IF         COND(&VALRLS *NE 'Y') THEN(GOTO +
                          CMDLBL(ENDJOB)) /* 6035 */

/*********************************************************************/
/* Markdown & Cash Departments Process      */
/*********************************************************************/

 /*  6225    CALL       PGM(RTL105)     */

 /* ALC_DISC:   ALCOBJ     OBJ((INVDISC *FILE *SHRUPD))  LXL   */
 /*            MONMSG     MSGID(CPF0000) EXEC(DO)        LXL   */
 /*            DLYJOB     DLY(300)                       LXL   */
 /*            GOTO       CMDLBL(ALC_DISC)               LXL   */
 /*            ENDDO                                     LXL   */

             CALL       PGM(RTL105B)
 /*LXL021104A           DLCOBJ     OBJ((INVDISC *FILE *SHRUPD))      */

/*********************************************************************/
/* CALL FOR DM MARKDOWN ANALYSIS BUILD  */
/*********************************************************************/
             CALL       PGM(MRK570CL)
/*********************************************************************/
/* Capture Rate Summary File build.  */
/*********************************************************************/

             CALL       PGM(LNT001CL) PARM(&MBR)

/*********************************************************************/
/* 5887 Capture Cash Register Pick-ups and Load Loss Prevention */
/* 5887    Data Base */
/*********************************************************************/

             CALL       PGM(RLP5102) /* 5887 */

/*********************************************************************/
/*   DELETE T-LOG FILE OVERRIDES                                     */
/*********************************************************************/
             DLTOVR     FILE(CRSATLOG)
             DLTOVR     FILE(CRSUTLOG)

/*********************************************************************/
/*     Edit converted transaction strings - Generate INVTRNs         */
/*********************************************************************/

 /*          CALL       PGM(POM811CL)    Receiving Edit */
 /*          CALL       PGM(TRF409CL)    Transfer Edit */
 /*          CALL       PGM(TR0509R)    Get Transfers */
 /*          CALL       PGM(MRK501CL)    Bulletins & Markup/dwn Edit */
 /*          CALL       PGM(RTV500CL)    Return to Vendor Edit */
 /*          CALL       PGM(ICY915)     EDIT COUNTS TO NEW FILE */
 /*          CALL       PGM(ICY515CL)    Counts Edit */

/*********************************************************************/
/*   SEND TO NAVISTORE                                               */
/*********************************************************************/

/* 9743 */   CALL       PGM(LP500CL) PARM('CRSATLOG' &MBR)

/*********************************************************************/
/*        Copy INVTRN member to HarteHanks for daily download        */
/*********************************************************************/
             DLTOVR     FILE(INVTRN)

 COPYINV:    CHKOBJ     OBJ(INVTRN) OBJTYPE(*FILE) MBR(HARTEHANKS)
             MONMSG     MSGID(CPF9815) EXEC(DO)
             ADDPFM     FILE(INVTRN) MBR(HARTEHANKS)
             ENDDO

             CPYF       FROMFILE(INVTRN) TOFILE(INVTRN) +
                          FROMMBR(&MBR) TOMBR(HARTEHANKS) +
                          MBROPT(*ADD) INCREL((*IF ITRTYP *EQ 11) +
                          (*OR ITRTYP *EQ 21) (*OR ITRTYP *EQ 12) +
   /*50502*/              (*OR ITRTYP *EQ 22) (*OR ITRTYP *EQ 98))
             MONMSG     MSGID(CPF0000)

/*********************************************************************/
/*               Process Generated Transactions                      */
/*********************************************************************/

             OVRDBF     FILE(INVTRN) MBR(&MBR) SECURE(*YES)
             CALL   PGM(INV039JQ) PARM(&MBR)

/*********************************************************************/
/*                        Cleanup                                    */
/*********************************************************************/

             CALL       PGM(ZAPMBR) PARM('INVTRN  ' &MBR)
             CALL       PGM(ZAPMBR) PARM('CRSITLOG' &MBR)
             DLTOVR     FILE(INVTRN)
             DLTOVR     FILE(CRSITLOG)
 /* 8930 */  DLTOVR     FILE(EGCTRN)


 DLT_LIB:    DLTLIB     LIB(&LIBNAM)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             DLYJOB     DLY(60)
             GOTO       CMDLBL(DLT_LIB)
             ENDDO

    /* Blank out data area for forced matching program         */
             CHGDTAARA  DTAARA(MATCH) VALUE(' ')

ENDJOB:      ENDPGM
