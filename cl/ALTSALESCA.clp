             PGM        PARM(&STR# &SYS#)
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : RETRIEVE ALTERNATE SERVER SALES   */
         /*                                                          */
         /*   DATE WRITTEN       : MARCH 31, 2000                    */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&STR#) TYPE(*CHAR) LEN(5)
             DCL        VAR(&RSSYS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&RSPRF) TYPE(*CHAR) LEN(10) VALUE('REDACT')
             DCL        VAR(&RSPWD) TYPE(*CHAR) LEN(10) VALUE('REDACT')
             DCL        VAR(&FTPTYP) TYPE(*CHAR) LEN(3) VALUE('GET')
             DCL        VAR(&RSFIL) TYPE(*CHAR) LEN(10)
             DCL        VAR(&BIN) TYPE(*CHAR) LEN(1)
             DCL        VAR(&SYS#) TYPE(*CHAR) LEN(5)
             DCL        VAR(&OKA) TYPE(*CHAR) LEN(1)
             DCL        VAR(&OKU) TYPE(*CHAR) LEN(1)
             DCL        VAR(&OKEJ) TYPE(*CHAR) LEN(1)

             DCL        VAR(&ASLFM) TYPE(*CHAR) LEN(50) +
                          VALUE('/QSYS.LIB/FTPLIB.LIB/UPLD')

             DCL        VAR(&RSDIF) TYPE(*CHAR) LEN(100) +
                          VALUE('/QLANSRV/NETDRIVE/HOLDPOS/')

             DCL        VAR(&QMM) TYPE(*CHAR) LEN(2)
             DCL        VAR(&QDD) TYPE(*CHAR) LEN(2)
             DCL        VAR(&QYY) TYPE(*CHAR) LEN(2)

             DCL        VAR(&QHR) TYPE(*CHAR) LEN(2)
             DCL        VAR(&QMIN) TYPE(*CHAR) LEN(2)
             DCL        VAR(&QSEC) TYPE(*CHAR) LEN(2)
             DCL        VAR(&MSGTXT) TYPE(*CHAR) LEN(132)
             DCL        VAR(&PAGE) TYPE(*CHAR) LEN(1)
             DCL        VAR(&PAGETXT) TYPE(*CHAR) LEN(40)
         /*----------------------------------------------------------*/
         /*        RETRIEVE PROGRAM VARIABLES                        */
         /*----------------------------------------------------------*/
         /*                                                          */
             RTVSYSVAL  SYSVAL(QMONTH) RTNVAR(&QMM)
             RTVSYSVAL  SYSVAL(QDAY) RTNVAR(&QDD)
             RTVSYSVAL  SYSVAL(QYEAR) RTNVAR(&QYY)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             CHGVAR     VAR(&RSSYS) VALUE('LNT' *TCAT &SYS#)
             CRTPF      FILE(QTEMP/FTPCMD) RCDLEN(128)
             MONMSG     MSGID(CPF0000)

             CRTPF      FILE(QTEMP/FTPLOG) RCDLEN(80)
             MONMSG     MSGID(CPF0000)

             DLTF       FILE(FTPLIB/('A' *TCAT &STR# *TCAT '0001'))
             MONMSG     MSGID(CPF0000)
             DLTF       FILE(FTPLIB/('E' *TCAT &STR# *TCAT '0001'))
             MONMSG     MSGID(CPF0000)

             RMVM       FILE(FTPLIB/UPLDSA) MBR('A' *TCAT &STR# +
                          *TCAT '0001')
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(FTPLIB/UPLDSU) MBR('A' *TCAT &STR# +
                          *TCAT '0001')
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(FTPLIB/UPLDEJ) MBR('E' *TCAT &STR# +
                          *TCAT '0001')
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
             CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE(&RSDIF *TCAT 'SA' *TCAT +
                          &STR# *TCAT '.01')
             CHGVAR     VAR(&ASLFM) VALUE(&ASLFM *TCAT 'SA.FILE/A' +
                          *TCAT &STR# *TCAT '0001.MBR')
             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OKA)
             DLTOVR     FILE(*ALL)

             CPYF       FROMFILE(QTEMP/FTPLOG) TOFILE(FTPLOG/FTPLOG) +
                          TOMBR('A' *TCAT &STR# *TCAT '0001') +
                          MBROPT(*ADD) CRTFILE(*YES) FMTOPT(*NOCHK)
         /*----------------------------------------------------------*/
             CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/QLANSRV/NETDRIVE/HOLDPOS/')
             CHGVAR     VAR(&ASLFM) VALUE('/QSYS.LIB/FTPLIB.LIB/UPLD')

             CHGVAR     VAR(&RSDIF) VALUE(&RSDIF *TCAT 'SU' *TCAT +
                          &STR# *TCAT '.01')
             CHGVAR     VAR(&ASLFM) VALUE(&ASLFM *TCAT 'SU.FILE/A' +
                          *TCAT &STR# *TCAT '0001.MBR')
             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OKU)
             DLTOVR     FILE(*ALL)

             CPYF       FROMFILE(QTEMP/FTPLOG) TOFILE(FTPLOG/FTPLOG) +
                          TOMBR('A' *TCAT &STR# *TCAT '0001') +
                          MBROPT(*ADD) CRTFILE(*YES) FMTOPT(*NOCHK)

             IF         COND((&OKA = 'Y') *AND (&OKU = 'Y')) THEN(DO)
             CRTPF      FILE(FTPLIB/('A' *TCAT &STR# *TCAT '0001')) +
                          RCDLEN(10)
             RTVSYSVAL  SYSVAL(QHOUR) RTNVAR(&QHR)
             RTVSYSVAL  SYSVAL(QMINUTE) RTNVAR(&QMIN)
             RTVSYSVAL  SYSVAL(QSECOND) RTNVAR(&QSEC)
             CHGVAR     VAR(%SST(&MSGTXT 15 7)) VALUE('REDACT')
             CHGVAR     VAR(%SST(&MSGTXT 22 8)) VALUE('LNT' *TCAT +
                          &STR#)
             CHGVAR     VAR(%SST(&MSGTXT 33 8)) VALUE(&QMM *CAT '/' +
                          *CAT &QDD *CAT '/' *CAT &QYY)
             CHGVAR     VAR(%SST(&MSGTXT 42 8)) VALUE(&QHR *CAT ':' +
                          *CAT &QMIN *CAT ':' *CAT &QSEC)
             CHGVAR     VAR(%SST(&MSGTXT 77 55)) VALUE('MSG ALT +
                          Sales retrieved (CMD - ALTSALES)')
             CALL       PGM(RCVNWSR) PARM(&MSGTXT)
             ENDDO
         /*----------------------------------------------------------*/
             CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/QLANSRV/NETDRIVE/HOLDPOS/')
             CHGVAR     VAR(&ASLFM) VALUE('/QSYS.LIB/FTPLIB.LIB/UPLD')

             CHGVAR     VAR(&RSDIF) VALUE(&RSDIF *TCAT 'EJ' *TCAT +
                          &STR# *TCAT '.01')
             CHGVAR     VAR(&ASLFM) VALUE(&ASLFM *TCAT 'EJ.FILE/E' +
                          *TCAT &STR# *TCAT '0001.MBR')
             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OKEJ)
             DLTOVR     FILE(*ALL)

             CPYF       FROMFILE(QTEMP/FTPLOG) TOFILE(FTPLOG/FTPLOG) +
                          TOMBR('A' *TCAT &STR# *TCAT '0001') +
                          MBROPT(*ADD) CRTFILE(*YES) FMTOPT(*NOCHK)

             IF         COND(&OKEJ = 'Y') THEN(CRTPF +
                          FILE(FTPLIB/('E' *TCAT &STR# *TCAT +
                          '0001')) RCDLEN(10))

 ENDCLPGM:   ENDPGM
