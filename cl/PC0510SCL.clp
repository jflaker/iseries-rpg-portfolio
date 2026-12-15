/********************************************************************/
/*                                                                  */
/* 5769SS1 V4R5M0 000526     RTVCLSRC Output     09/06/02 11:03:54  */
/*                                                                  */
/* Program name . . . . . . . . . . . . . . :   PC0510SCL         PN*/
/* Library name . . . . . . . . . . . . . . :   LNTOBJ            PL*/
/* Original source file . . . . . . . . . . :   MMSRCLNT          SN*/
/* Library name . . . . . . . . . . . . . . :   PGMSRC            SL*/
/* Original source member . . . . . . . . . :   PC0510SCL         SM*/
/* Source file change                                               */
/*   date/time  . . . . . . . . . . . . . . :   06/27/97 16:45:44 SC*/
/* Patch option . . . . . . . . . . . . . . :   *NOPATCH          PO*/
/* User profile . . . . . . . . . . . . . . :   *USER             UP*/
/* Text . . . : Screen for store selection for master build       TX*/
/* Owner  . . . . . . . . . . . . . . . . . :   *COMPANY*            OW*/
/* Patch change ID  . . . . . . . . . . . . :                     PC*/
/* Patch APAR ID  . . . . . . . . . . . . . :                     PA*/
/* User mod flag  . . . . . . . . . . . . . :   *YES              UM*/
/*                                                                ED*/
/*  JXF 9/6/2002 ADJUST SCREEN TO 5NUMERIC */
/*                                                                ED*/
/********************************************************************/
 BEGIN:      PGM
             DCLF       FILE(PC0510FM)
             DCL        VAR(&VALID) TYPE(*CHAR) LEN(1)
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(5)
             DCL        VAR(&STR4) TYPE(*DEC) LEN(4 0)
             DCL        VAR(&USER) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&SYSNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&YN) TYPE(*CHAR) LEN(1)
             DCL        VAR(&FILE) TYPE(*CHAR) LEN(10) VALUE('PCPOSDF')
             DCL        VAR(&SMBR) TYPE(*CHAR) LEN(10)
 SCRN:       CALL       PGM(MENU13) PARM(&CTLCTR &CTLSCR)
             RTVJOBA    JOB(&USER)
             RTVNETA    SYSNAME(&SYSNAM)
             CHGVAR     VAR(&PGMNAM) VALUE('PC0510OT')

 START:      SNDRCVF
             CHGVAR     VAR(&ERROR) +
                          VALUE('                                ')
             IF         COND(&IN03 *EQ '1') THEN(GOTO CMDLBL(ENDPGM))
             IF         COND(&STR *EQ 0) THEN(DO)
             CHGVAR     VAR(&ERROR) VALUE('Store number can not be +
                          zero')
             CHGVAR     VAR(&STR) VALUE(0)
             GOTO       CMDLBL(START)
             ENDDO

             CHGVAR     VAR(&STORE) VALUE(&STR)
             CHGVAR     VAR(&STR4) VALUE(%SST(&STORE 2 4))
             CALL       PGM(CHKSTR#) PARM(&STR4 &VALID)
             IF         COND(&VALID *EQ 'N') THEN(DO)
             CHGVAR     VAR(&ERROR) VALUE('STORE NUMBER INVALID, TRY +
                          AGAIN')
             CHGVAR     VAR(&STR) VALUE(0)
             GOTO       CMDLBL(START)
             ENDDO

             CHGVAR     VAR(&JOBNAM) VALUE('BLDMST' *CAT +
                          (%SST(&STORE 2 4)))
             CHGVAR     VAR(&SMBR) VALUE('S' *CAT &STORE)
             CHGVAR     VAR(&YN) VALUE(' ')
             CALL       PGM(PC0572R) PARM(&STORE &FILE &SMBR &YN)
             IF         COND(&YN *EQ 'Y') THEN(DO)
             CHGVAR     VAR(&ERROR) VALUE('This store is on hold, +
                          try again later!')
             GOTO       CMDLBL(START)
             ENDDO

             IF         COND(&IN07 = '0') THEN(DO)
             CHGVAR     VAR(&ERROR) VALUE('You must hit F7 to Submit +
                          job')
             GOTO       CMDLBL(START)
             ENDDO

             SBMJOB     CMD(CALL PGM(PC0510OTCL) PARM(&STORE)) +
                          JOB(&JOBNAM)
             CALL       PGM(MSGJOBQ) PARM(&JOBNAM)
             RCLRSC
 ENDPGM:     ENDPGM
