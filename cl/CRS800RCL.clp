/*********************************************************************/
/*              *COMPANY*                                            */
/*********************************************************************/
/* DATE:                                                             */
/* AUTHOR:                                                           */
/*   COPY OF CRS800CL  - SHORTENED TO JUST RERUN TLOG THRU...        */
/* SYSTEM: 4690 POS SYSTEM                                           */
/* DESCRIPTION: SETUP UPLOAD FOR TLOG CONVERSION FROM STORE SYSTEM   */
/*              TO ADD NEW COMP PRICE PROGRAM TO JOB STREAM          */
/* NOTE:                                                             */
/* ALL CHANGES AS PER LINDA LIN   ** TLOG EXPERT                     */
/*********************************************************************/
/** ******************************************************************/
/*        Modification Log                                           */
/*  11/19/96  BXG   ADD REPLACE RTL105 WITH RTL105B                  */
/*  6225            TO HANDLE NEW TRANS# AND DISC CODES.             */
/*  04/02/97  BXG   ADD COMP PRICE PGM PC0520CL TO PICK UP STORE     */
/*  6695            COMP PRICES.                                     */
/* 05/05/99  GXB #8565 ADDED COND FOR PARM $RLS WHEN STORE RELEASE   */
/*                     PROGRAM IS CALLED                             */
/* 06/01/99  PXP #8499 ADDED CALL TO CRS303 TO UPDATE CSHBAR FILE    */
/* 11/15/99  PXP #9487 OVERRIDE FOR CRS301 TO WRITE TO MBR(EGCTRN)   */
/* 01/18/00 SXI 9743 -NAVISTORE MODS                                 */
/* 10/30/2001 FIX FOR DECIMAL DATA ERROR ON ZIPCODES (JXF)           */
/*                                                                   */
/* 11/07/2001 MXS MOVE PGM FIXERROR TO AFTER CRS300 SO CRSITLOG WILL */
/*                BE CREATED.                                        */
/* 03/27/02 SXI      -ADDED CALL FOR DM MARKDOWN ANALYSIS DETAIL     */
/* 05/31/02 STONE  KXK  EXPAND PARM ON CALL TO CRS303                */
/* 01/18/05 GXB-      RUN CRS301 UPC 13 VERSION IF STORE # IS MARKED */
/* SR# 40728          FOR THIS PROCESS                               */
/* 05/02/05 GXB-      ADDED '98' COUPON TYPE TO HARTE HANKS MEMBER   */
/* SR# 50502          SELECTION                                      */
/*********************************************************************/
 BEGIN:      PGM        PARM(&MBR &STR5)

             DCL        VAR(&STR5) TYPE(*CHAR) LEN(5)
             DCL        VAR(&STR4) TYPE(*CHAR) LEN(4)
 /* 6695 */  DCL        VAR(&FPLU) TYPE(*CHAR) LEN(1)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(8)
             DCL        VAR(&VALRLS) TYPE(*CHAR) LEN(1) /*6035 */
/*STONE      DCL        VAR(&STORE) TYPE(*CHAR) LEN(3)  */
/*STONE*/    DCL        VAR(&STORE) TYPE(*CHAR) LEN(4)
/* 5919*/    DCL        VAR(&RLS) TYPE(*CHAR) LEN(3)
/* 11105*/   DCL        VAR(&RECORDS) TYPE(*DEC) LEN(11 0) VALUE(0)
/*40728*/    DCL        VAR(&FLAG1) TYPE(*CHAR) LEN(1)
/*40728*/    DCL        VAR(&FLAG2) TYPE(*CHAR) LEN(1)

/*STONE      CHGVAR     VAR(&STORE) VALUE(%SST(&STR5 3 3))  */
/*STONE*/    CHGVAR     VAR(&STORE) VALUE(%SST(&STR5 2 4))
/*********************************************************************/
/*          VERIFY IF ANY RECORD EXIST IN INVTRN      SR# GXB11105   */
/*********************************************************************/
             CHKOBJ     OBJ(INVTRN) OBJTYPE(*FILE) MBR(&MBR)
             MONMSG     MSGID(CPF9815) EXEC(GOTO CMDLBL(ADDINV))
             CHKDBF     FILE(INVTRN) MBR(&MBR) NBRRCDS(&RECORDS)
             IF         COND(&RECORDS *GT 0) THEN(DO)
             SNDUSRMSG  MSG('SAVE INVTRN MEMBER AND RERUN PROGRAM')
                        GOTO CMDLBL(ENDJOB)
                        ENDDO
/*********************************************************************/
/*          Setup INVTRN members and overrides            */
/*********************************************************************/

 ADDINV:     CALL       ADDMBR ('INVTRN  ' &MBR)

             CLRPFM     FILE(INVTRN) MBR(&MBR)
             OVRDBF     FILE(INVTRN) MBR(&MBR) SECURE(*YES)

/*********************************************************************/
/* GET FULL PLU FLAG FOR PRICE WORKFILE  SR# 5005                    */
/*********************************************************************/
/* 6695 */   CALL       PGM(ICL018) PARM(&STORE &FPLU)

/*********************************************************************/
/* RUN COMP PRICE PROGRAM FROM THE STORES.   SR# 5005                */
/*********************************************************************/

/* 6695 */   IF         COND(&FPLU *EQ 'Y') THEN(DO)

/* 6695*/    CALL       PGM(PC0520CL) PARM(&STR5 &MBR)  /*Comp +
                          Prices */
             ENDDO

/* Override to correct member        */
             OVRDBF     FILE(CRSATLOG) TOFILE(*LIBL/CRSATLOG) MBR(&MBR)
             OVRDBF     FILE(CRSUTLOG) TOFILE(*LIBL/CRSUTLOG) MBR(&MBR)

/* Pre Process the TLOG file for post void   4/19/96 LXL */

         /*  CLRPFM CRSPSV  */
             CALL       ADDMBR ('CRSITLOG' &MBR)
             CLRPFM     FILE(CRSITLOG) MBR(&MBR)
             OVRDBF     FILE(CRSITLOG) MBR(&MBR) SECURE(*YES)

/* Convert TLOG To Sales Audit & Create INVTRN  */

/*********************************************************************/
/*          CALL STORE RELEASE PROGRAM                               */
/*********************************************************************/

             CALL       PGM(CRSVRSCL) PARM(&STORE &RLS)

/*********************************************************************/
/* Convert TLOG To Sales Audit & Create INVTRN  */
/*********************************************************************/
/*********************************************************************/
/* DETERMINE WHICH PROGRAM WILL BE CALLED WITH CORRESPONDING VERSION */
/*********************************************************************/
/*8565       IF         COND(&RLS *EQ '.2') THEN(DO)       */

/*8565*/     IF         COND(&RLS *EQ ' ') THEN(DO)
/*8565*/     CHGVAR     VAR(&RLS) VALUE('.0')
/*8565*/     CHGVAR     VAR(&VALRLS) VALUE('Y')
/*8565*/     ENDDO

/*8565*/     IF         COND(&RLS = '.0' *OR &RLS = '.2') THEN(DO)
             OVRDBF     FILE(EGCTRN) TOFILE(EGCTRN) MBR(EGCTRN) /* +
                          9487 */

             CALL       PGM(CRS300) PARM(&STR5)

/*MXS        CALL       PGM(FIXERROR) /* 10/30/2001 fix for decimal +
 11/07                    data error */

/*40728*/
/* PROCESS UPC13 WHEN FLAG2 FIELD IN POSSTRPF FILE ='E'    */
             CALL       PGM(POS505RA) PARM(&STORE &FLAG1 &FLAG2)

             IF         COND(&FLAG2 *EQ 'E')  THEN(DO)

             CALL       PGM(CRS301U) PARM(&STR5)
             ENDDO
             ELSE DO
             CALL       PGM(CRS301) PARM(&STR5)
             ENDDO

 /* 8499     CALL       PGM(CRS303) PARM(&STORE)    STONE DELETE*/
 /*STONE*/   CALL       PGM(CRS303) PARM(&STR5)
             CHGVAR     VAR(&VALRLS) VALUE('Y')
             ENDDO

/* 8565      IF         COND(&RLS *EQ '.2') THEN(DO)    5919 */
/* 5919      CALL       CRS300 &STR5                    8565 */
/* 5919      CALL       PGM(CRS301) PARM(&STR5)         8565 */
/* 6035      CHGVAR     VAR(&VALRLS) VALUE('Y')         8565 */
/* 5919      ENDDO                                      8565 */

/* 5919      IF         COND(&RLS *EQ '.0') THEN(DO)        8565 */
/* 5919      CALL       CRS100 &STR5                        8565 */
/* 5919      CALL       PGM(CRS101) PARM(&STR5)             8565 */
/* 6035      CHGVAR     VAR(&VALRLS) VALUE('Y')             8565 */
/* 5919      ENDDO                                          8565 */

/* 6035 */   IF         COND(&VALRLS *NE 'Y') THEN(GOTO CMDLBL(ENDJOB))


/* Markdown & Cash Departments Process      */

 /*  6225    CALL       PGM(RTL105)     */

             CALL       PGM(RTL105B)

/*********************************************************************/
/* CALL FOR DM MARKDOWN ANALYSIS BUILD  */
/*********************************************************************/
             CALL       PGM(MRK570CL)

/*********************************************************************/
/* Capture Rate Summary File build.  */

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
/*   SEND TO NAVISTORE                                               */
/*********************************************************************/

/* 9743 */   CALL       PGM(LP500CL) PARM('CRSATLOG' &MBR)

/*********************************************************************/
/*               Process Generated Transactions                      */
/*********************************************************************/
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
 /*50502*/                (*OR ITRTYP *EQ 22) (*OR ITRTYP *EQ 98))
             MONMSG     MSGID(CPF0000)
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

     /* ????????/   */
    /* Blank out data area for forced matching program         */
                CHGDTAARA  DTAARA(MATCH) VALUE(' ')

ENDJOB:      ENDPGM
