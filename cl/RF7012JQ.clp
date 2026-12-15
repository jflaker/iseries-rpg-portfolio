/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*                 |*COMPANY*                                       |*/
/*                                                                   */
/*===================================================================*/
/*===================================================================*/
/*                                                                   */
/*        PROGRAM NAME..:  RF7012JQ                                 |*/
/*        DATE CREATED..:  1996-06-24                               |*/
/*        S. R. NUMBER..:  5807                                     |*/
/*        WRITTEN BY....:  *REDACTED*                                  |*/
/*        DESCRIPTION...:  ASN INBOUND AUDIT                        |*/
/*                                                                   */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/* * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * * */
/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */
/*                                                                   */
/*        DATE MODIFIED.: 1997-11-06                                |*/
/*        S. R. NUMBER..: 7321                                      |*/
/*        CHANGED BY....: *REDACTED*                                   |*/
/*        DESCRIPTION...: CPY MBR USED TO FIRST MEMBER              |*/
/*                                                                   */
/*        DATE MODIFIED.: 2000-02-01                                |*/
/*        S. R. NUMBER..: 9804                                      |*/
/*        CHANGED BY....: SXC                                       |*/
/*        DESCRIPTION...: FIX BUG                                   |*/
/*                                                                   */
/*        DATE MODIFIED.: 2002-03-07                                |*/
/*        S. R. NUMBER..: STONE                                     |*/
/*        CHANGED BY....: *REDACTED*                                    |*/
/*        DESCRIPTION...: Recompile Only STONE - File INWRKAPF      |*/
/*                                                                   */
/*   DATEEMODIFIED.: 2002-04-22                                     |*/
/*   S. R  NUMBER..: STONE                                          |*/
/*   CHANGED BY....: JEFF FLAKER                                    |*/
/*   DESCPIPTION...: STORE NUMBER EXPANSION                         |*/
/*                                                                   */
/*        DATE MODIFIED.: 2003-02-20                                |*/
/*        S. R. NUMBER..: 00066                                     |*/
/*        CHANGED BY....: KXH                                       |*/
/*        DESCRIPTION...: PRINT BY SHIFT                            |*/
/*===================================================================*/
             PGM        PARM(&WHS &FDT &TDT &DS &CLRFIL &MBR &PRT +
                          &RLD &SHIFT &STRTM &ENDTM)

             DCL        VAR(&WHS) TYPE(*CHAR) LEN(4)
             DCL        VAR(&PRT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&RLD) TYPE(*CHAR) LEN(1)
             DCL        VAR(&FDT) TYPE(*CHAR) LEN(8)
             DCL        VAR(&TDT) TYPE(*CHAR) LEN(8)
             DCL        VAR(&DS) TYPE(*CHAR) LEN(1)
             DCL        VAR(&CLRFIL) TYPE(*CHAR) LEN(1)
             DCL        VAR(&ASN) TYPE(*CHAR) LEN(30)
             DCL        VAR(&BOL) TYPE(*CHAR) LEN(30)
             DCL        VAR(&VND) TYPE(*CHAR) LEN(6)
             DCL        VAR(&CARTONS) TYPE(*DEC) LEN(7 0)
             DCL        VAR(&NUMBERECS) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&NORECS) TYPE(*CHAR) LEN(1)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(8)
             DCL        VAR(&UNITS) TYPE(*DEC) LEN(9 0)
             DCL        VAR(&RETAIL) TYPE(*DEC) LEN(11 2)
             DCL        VAR(&WHSMBR) TYPE(*CHAR) LEN(8) +
                          VALUE('WHSxxxx ')
/* 00066                      */
             DCL        VAR(&SHIFT) TYPE(*CHAR) LEN(1)
             DCL        VAR(&STRTM) TYPE(*CHAR) LEN(6)
             DCL        VAR(&ENDTM) TYPE(*CHAR) LEN(6)
/* 00066                      */

/* SET UP MEMBER IN WORK FILE */
             CALL       PGM(ADDMBR) PARM('INWORKPF' &MBR)

/* GET RECORDS FROM INAUDDPF */
             OVRDBF     FILE(INWORKPF) MBR(&MBR)
             OVRDBF     FILE(WORKFILE) MBR(&MBR)
             CALL       PGM(RF7015D) PARM(&WHS &FDT &TDT &STRTM &ENDTM)



/* XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX */
             IF         COND(&DS *EQ 'D') THEN(GOTO CMDLBL(DETAIL))
/* XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX */

/* SET UP MEMBERS IN WORK FILES */
             CALL       PGM(ADDMBR) PARM('INWRKSPF' &MBR)
             CALL       PGM(ADDMBR) PARM('INWRKAPF' &MBR)

/* GET ASN RECORDS TO PROCESS */
             OVRDBF     FILE(INWRKAPF) MBR(&MBR)
             CALL       PGM(RF7015E) PARM(&WHS &FDT &TDT)
/************CPYF       FROMFILE(ASNSUML4) TOFILE(INWRKAPF) +
                          TOMBR(&MBR) MBROPT(*ADD) FROMKEY(*BLDKEY +
                          (&WHS &FDT)) TOKEY(*BLDKEY (&WHS &TDT)) */

/* LOAD SUMMARY FILE */
             OVRDBF     FILE(INWRKSPF) MBR(&MBR)
             CALL       PGM(RF7015B)
             CALL       PGM(RF7015C)
             CALL       PGM(RF7016)
             CALL       PGM(RF7050)
             CALL       PGM(RF7020)

             ADDLFM     FILE(INWRKSL1) MBR(&MBR) +
                          DTAMBRS((INWRKSPF (&MBR)))
             OVRDBF     FILE(INWRKSL1) MBR(&MBR)
             CALL       PGM(RF7017) PARM(&WHS &FDT &TDT &DS)
             DLTOVR     FILE(*ALL)

             IF         COND(&CLRFIL *EQ 'Y') THEN(DO)
             CHGVAR     VAR(%SST(&WHSMBR 4 4)) VALUE(&WHS)
             CLRPFM     FILE(INWRKSPF) MBR(&WHSMBR)
             CPYF       FROMFILE(INWRKSPF) TOFILE(INWRKSPF) +
                          FROMMBR(&MBR) TOMBR(&WHSMBR) +
                          MBROPT(*ADD) FROMRCD(1)
             ENDDO

             RMVM       FILE(INWRKSL1) MBR(&MBR)
             RMVM       FILE(INWRKSPF) MBR(&MBR)
             RMVM       FILE(INWRKAPF) MBR(&MBR)

/* XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX */
             IF         COND(&DS *EQ 'B') THEN(GOTO CMDLBL(BOTH))
/* XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX */

             RMVM       FILE(INWORKPF) MBR(&MBR)
             RMVM       FILE(WORKFILE) MBR(&MBR)
             RETURN

 BOTH:       CALL       PGM(ADDMBR) PARM('INWRKDPF' &MBR)
             OVRDBF     FILE(INWRKDPF) MBR(&MBR)
             OVRDBF     FILE(INWORKPF) MBR(&MBR)

 CHECKB:     RTVMBRD    FILE(WORKFILE) MBR(&MBR) NBRCURRCD(&NUMBERECS)
             IF         COND(&NUMBERECS *EQ 0) THEN(DO)
             DLTOVR     FILE(*ALL)
             RMVM       FILE(INWRKDPF) MBR(&MBR)
             RMVM       FILE(INWORKPF) MBR(&MBR)
             RMVM       FILE(WORKFILE) MBR(&MBR)
             RETURN
             ENDDO

             CHGVAR     VAR(&CARTONS) VALUE(0)
             CHGVAR     VAR(&UNITS) VALUE(0)
             CHGVAR     VAR(&RETAIL) VALUE(0)
             OVRDBF     FILE(WORKFILE) MBR(&MBR) FRCRATIO(1)

             CALL       PGM(RF7013) PARM(&WHS &BOL &VND &NORECS)

             IF         COND(&NORECS = 'N') THEN(DO)
             CALL       PGM(RF7013B) PARM(&WHS &BOL &VND &CARTONS +
                          &UNITS &RETAIL)
             IF         COND(&PRT = 'Y') THEN(CALL PGM(RF7014A) +
                          PARM(&WHS &BOL &VND &CARTONS &FDT &TDT +
                          &DS &UNITS &RETAIL &SHIFT))
/*           IF         COND(&RLD = 'Y') THEN(CALL PGM(RF7022) +
                          PARM(&WHS &BOL &VND)) */

/*           IF         COND(&RLD = 'Y') THEN(CALL PGM(RF7023) +
                          PARM(&WHS &BOL &VND &CARTONS &FDT &TDT +
                          &DS &UNITS &RETAIL)) */


             ENDDO

             CLRPFM     FILE(INWRKDPF) MBR(&MBR)
             DLTOVR     FILE(WORKFILE)
             GOTO       CMDLBL(CHECKB)

/* XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX */

 DETAIL:     CALL       PGM(ADDMBR) PARM('INWRKDPF' &MBR)
             OVRDBF     FILE(INWRKDPF) MBR(&MBR)
             OVRDBF     FILE(INWORKPF) MBR(&MBR)

 CHECKD:     RTVMBRD    FILE(WORKFILE) MBR(&MBR) NBRCURRCD(&NUMBERECS)
             IF         COND(&NUMBERECS *EQ 0) THEN(DO)
             DLTOVR     FILE(*ALL)
             RMVM       FILE(INWRKDPF) MBR(&MBR)
             RMVM       FILE(INWORKPF) MBR(&MBR)
             RMVM       FILE(WORKFILE) MBR(&MBR)
             RETURN
             ENDDO

             CHGVAR     VAR(&CARTONS) VALUE(0)
             CHGVAR     VAR(&UNITS) VALUE(0)
             CHGVAR     VAR(&RETAIL) VALUE(0)
             OVRDBF     FILE(WORKFILE) MBR(&MBR) FRCRATIO(1)

             CALL       PGM(RF7013) PARM(&WHS &BOL &VND &NORECS)

             IF         COND(&NORECS = 'N') THEN(DO)
             CALL       PGM(RF7013B) PARM(&WHS &BOL &VND &CARTONS +
                          &UNITS &RETAIL)
             CALL       PGM(RF7014) PARM(&WHS &BOL &VND &CARTONS +
                          &FDT &TDT &DS &UNITS &RETAIL)
             ENDDO

             CLRPFM     FILE(INWRKDPF) MBR(&MBR)
             DLTOVR     FILE(WORKFILE)
             GOTO       CMDLBL(CHECKD)

             ENDPGM
