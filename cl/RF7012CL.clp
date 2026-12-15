/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*                 |*COMPANY*                                       |*/
/*                                                                   */
/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*        PROGRAM NAME..:  RF7012CL                                 |*/
/*        DATE CREATED..:  1996-06-24                               |*/
/*        S. R. NUMBER..:  5807                                     |*/
/*        WRITTEN BY....:  *REDACTED*                                  |*/
/*        DESCRIPTION...:  ASN INBOUND AUDIT                        |*/
/*                                                                   */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/* * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * * */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/*                                                                   */
/*        DATE MODIFIED.: 2000-02-22                                |*/
/*        S. R. NUMBER..: 9920                                      |*/
/*        CHANGED BY....: SXC                                       |*/
/*        DESCRIPTION...: ADD NEW VAR TO PASS IN RF7012             |*/
/*                                                                   */
/*                                                                   */
/*   DATE MODIFIED.: 2002-04-22                                      */
/*   S. R. NUMBER..: STONE                                           */
/*   CHANGED BY....: JEFF FLAKER                                     */
/*   DESCRIPTION...: STORE NUMBER EXPANSION                          */
/*                                                                   */
/*        DATE MODIFIED.: 2003-01-08                                |*/
/*        S. R. NUMBER..: KH00066                                   |*/
/*        CHANGED BY....: KXH                                       |*/
/*        DESCRIPTION...: SELECT 1ST OR 2ND SHIFT.                  |*/

/*   DATE MODIFIED.: 2004-03-16                                      */
/*   S. R. NUMBER..: WXQ22                                           */
/*   CHANGED BY....: WXQ                                             */
/*   DESCRIPTION...: ADD CALL TO LOAD VCW                            */
/*===================================================================*/
             PGM

             DCL        VAR(&MBR) TYPE(*CHAR) LEN(8)
             DCL        VAR(&WAREHOUSE) TYPE(*CHAR) LEN(4)
             DCL        VAR(&FROMDATE) TYPE(*CHAR) LEN(8)
             DCL        VAR(&TODATE) TYPE(*CHAR) LEN(8)
             DCL        VAR(&DETLSUMM) TYPE(*CHAR) LEN(1)
             DCL        VAR(&CLRFILE) TYPE(*CHAR) LEN(1)
             DCL        VAR(&KILL) TYPE(*CHAR) LEN(1)
             DCL        VAR(&WHS) TYPE(*CHAR) LEN(4)
             DCL        VAR(&PRINT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&RELOAD) TYPE(*CHAR) LEN(1)
             /*00066                  */
             DCL        VAR(&SHIFT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&STRTM) TYPE(*CHAR) LEN(6)
             DCL        VAR(&ENDTM) TYPE(*CHAR) LEN(6)
             /*00066                  */

 AGAIN:      CALL       PGM(MBRGET) PARM(&MBR)
             CALL       PGM(ADDMBR) PARM('WORKFILE' &MBR)

             OVRDBF     FILE(WORKFILE) MBR(&MBR)
             CALL       PGM(RF7012) PARM(&WAREHOUSE &FROMDATE +
                          &TODATE &DETLSUMM &CLRFILE &KILL &WHS +
                          &PRINT &RELOAD &SHIFT &STRTM &ENDTM)
             DLTOVR     FILE(*ALL)

             IF         COND(&KILL *EQ 'Y') THEN(DO)
             CALL       PGM(ZAPMBR) PARM('WORKFILE' &MBR)
             GOTO       CMDLBL(ENDCL)
             ENDDO
/* LOAD VCW                   */
             IF         COND(&RELOAD = 'Y') THEN(DO)
             CALL       PGM(WHERRTVR4) PARM(&WAREHOUSE)
             ENDDO

             CHGDTAARA  DTAARA(*LDA (501 10)) VALUE('INB_AUDIT')
             CALL       PGM(SBM011) PARM('RF7012JQ' &WAREHOUSE +
                          &FROMDATE &TODATE &DETLSUMM &CLRFILE &MBR +
                          &PRINT &RELOAD &SHIFT &STRTM &ENDTM)

             CALL       PGM(MSGJOBQ) PARM('RF7012JQ')
             CHGDTAARA  DTAARA(*LDA (501 10)) VALUE('         ')

             GOTO       CMDLBL(AGAIN)

 ENDCL:      ENDPGM
