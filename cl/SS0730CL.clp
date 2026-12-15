/*==================================================================*/
/*               |*COMPANY*                                        |*/
/*==================================================================*/
/*| PROGRAM NAME..: SS0730CL                                       |*/
/*| DATE CREATED..: 03-11-97                                       |*/
/*| S. R. NUMBER..: 6581                                           |*/
/*| WRITTEN BY....: AXG                                            |*/
/*| DESCRIPTION...: THIS PROGRAM WILL RECEIVE STORE PC Dir LISTING |*/
/*|                 AND EXTRACT OBJECT DATA INTO PF-POSDIRPF       |*/
/*|================================================================|*/
/*|                    PROGRAM MODIFICATIONS LOG|                  |*/
/*|================================================================|*/
/*| JEFF FLAKER    SLIGHT LOGIC CHANGE                             |*/
/*| 03/15/2004                                                     |*/
/*==================================================================*/
             PGM        PARM(&LIBNAM)

             DCL        VAR(&LIBNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&STR5) TYPE(*CHAR) LEN(5)
             DCL        VAR(&JOB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&NBRCURRCD) TYPE(*DEC) LEN(10 0)
             DCL        VAR(&FAILURE) TYPE(*CHAR) LEN(1)
             DCL        VAR(&PGMERR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DSTD) TYPE(*CHAR) LEN(40)
             DCL        VAR(&DOCD) TYPE(*CHAR) LEN(44)
             DCL        VAR(&MSG) TYPE(*CHAR) LEN(500)
        /*=======================================================*/
        /*   GET JOB NAME TO EXTRACT STORE NUMBER                */
        /*=======================================================*/
             RTVJOBA    JOB(&JOB)
             CHGVAR     VAR(&STR5) VALUE(%SST(&JOB 6 5))

             RTVMBRD    FILE(&LIBNAM/UPLDPC) NBRCURRCD(&NBRCURRCD)
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(DLT_LIB))
             IF         COND(&NBRCURRCD = 0) THEN(GOTO CMDLBL(DLT_LIB))

             ADDLIBLE   LIB(&LIBNAM) POSITION(*FIRST)

             CALL       PGM(PCDIRPROCR) PARM(&STR5 &FAILURE)

        /*=======================================================*/
        /*        CLEANUP AFTER JOB DELETE TEMP LIB              */
        /*=======================================================*/
 DLT_LIB:    RMVLIBLE   LIB(&LIBNAM)
             DLTLIB     LIB(&LIBNAM)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             DLYJOB     DLY(2)
             GOTO       CMDLBL(DLT_LIB)
             ENDDO

             IF         COND(&FAILURE = 'Y') THEN(DO)
             CHGVAR     VAR(&PGMERR) VALUE('PCDIRERROR')
             CHGVAR     VAR(&DSTD) VALUE('PC DIRECTORY PROCESS HAD +
                          AN ERROR')
             CHGVAR     VAR(&DOCD) VALUE('PC DIRECTORY PROCESS HAD +
                          AN ERROR')
             CHGVAR     VAR(&MSG) VALUE('PCDIRPROCR for Store#' +
                          *BCAT &STR5 *BCAT 'Had an error.  The +
                          Library' *BCAT &LIBNAM *BCAT 'was deleted +
                          and the file is being re-retrieved from +
                          the store server')
             SBMJOB     CMD(CALL PGM(SS0721CL) PARM(&STR5)) +
                          JOB('DIR_' *CAT &STR5) JOBD(LNTJOBD) +
                          JOBQ(NTPOLLQ)
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)
             ENDDO
 ENDCL:      ENDPGM
