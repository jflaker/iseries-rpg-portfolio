             PGM        PARM(&STR# &DATE)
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
             DCL        VAR(&DATE) TYPE(*CHAR) LEN(6)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&YN) TYPE(*CHAR) LEN(1) VALUE('N')
             DCL        VAR(&RSSYS) TYPE(*CHAR) LEN(10)
             DCL        VAR(&RSPRF) TYPE(*CHAR) LEN(10) VALUE('REDACT')
             DCL        VAR(&RSPWD) TYPE(*CHAR) LEN(10) VALUE('REDACT')
             DCL        VAR(&FTPTYP) TYPE(*CHAR) LEN(3) VALUE('GET')
             DCL        VAR(&RSFIL) TYPE(*CHAR) LEN(10)
             DCL        VAR(&BIN) TYPE(*CHAR) LEN(1)
             DCL        VAR(&SYS#) TYPE(*CHAR) LEN(5)
             DCL        VAR(&OK) TYPE(*CHAR) LEN(1)
             DCL        VAR(&ASLFM) TYPE(*CHAR) LEN(100)
             DCL        VAR(&RSDIF) TYPE(*CHAR) LEN(100)
             DCL        VAR(&COUNT#) TYPE(*DEC) LEN(2 0) VALUE(1)
             DCL        VAR(&COUNT@) TYPE(*CHAR) LEN(2)
             DCL        VAR(&EXT) TYPE(*CHAR) LEN(4)

             DCL        VAR(&SEQNUM) TYPE(*CHAR) LEN(9)
             DCL        VAR(&SEQNUM4) TYPE(*CHAR) LEN(4)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             CHGVAR     VAR(&RSSYS) VALUE('LNT' *TCAT &STR#)
             CRTPF      FILE(QTEMP/FTPCMD) RCDLEN(128)
             MONMSG     MSGID(CPF0000)
             CRTPF      FILE(QTEMP/FTPLOG) RCDLEN(80)
             MONMSG     MSGID(CPF0000)
             CRTPF      FILE(QTEMP/SALOG) RCDLEN(256) SIZE(*NOMAX)
             MONMSG     MSGID(CPF0000)

             CALL       PGM(GETSEQNUM) PARM(&SEQNUM)
             CHGVAR     VAR(&SEQNUM4) VALUE(%SST(&SEQNUM 6 4))
             CHGVAR     VAR(&MBR) VALUE('S' *TCAT &STR# *TCAT &SEQNUM4)

             DLTF       FILE(FTPLIB/&MBR)
             MONMSG     MSGID(CPF0000)

             RMVM       FILE(FTPLIB/UPLDSA) MBR(&MBR)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(FTPLIB/UPLDSU) MBR(&MBR)
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
         /*        GET POLDRIVE/SALOG                                */
         /*----------------------------------------------------------*/
 POLDRIVE:   CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(QTEMP/SALOG) MBR(*ALL)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&EXT) VALUE('.NEW')

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/POLDRIVE/' *TCAT 'SA' +
                          *TCAT &STR# *TCAT &EXT)
             CHGVAR     VAR(&ASLFM) +
                          VALUE('/qsys.lib/QTEMP.lib/SALOG.file/' +
                          *TCAT &MBR *TCAT '.mbr')

             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             SNDPGMMSG  MSG('RETRIEVING' *BCAT &RSDIF *BCAT 'TO' +
                          *BCAT &ASLFM) TOPGMQ(*SAME)
             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OK)
             DLTOVR     FILE(*ALL)

         /*----------------------------------------------------------*/
             IF         COND(&OK = 'Y') THEN(DO)
             CALL       PGM(PROCSALOG) PARM(&STR# &DATE &MBR &EXT +
                          &OK &YN)
             IF         COND((&YN = 'Y') *OR (&OK = 'N')) THEN(GOTO +
                          CMDLBL(ENDCLPGM)) /* &ok returned from +
                          CALL */
             ENDDO
         /*----------------------------------------------------------*/
         /*        GET .REG FILE                                     */
         /*----------------------------------------------------------*/
 REG:        CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(QTEMP/SALOG) MBR(*ALL)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&EXT) VALUE('.REG')

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/NETDRIVE/POS/' *TCAT 'SA' +
                          *TCAT &STR# *TCAT &EXT)
             CHGVAR     VAR(&ASLFM) +
                          VALUE('/qsys.lib/QTEMP.lib/SALOG.file/' +
                          *TCAT &MBR *TCAT '.mbr')

             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             SNDPGMMSG  MSG('RETRIEVING' *BCAT &RSDIF *BCAT 'TO' +
                          *BCAT &ASLFM) TOPGMQ(*SAME)
             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OK)
             DLTOVR     FILE(*ALL)

         /*----------------------------------------------------------*/
             IF         COND(&OK = 'Y') THEN(DO)
             CALL       PGM(PROCSALOG) PARM(&STR# &DATE &MBR &EXT +
                          &OK &YN)
             IF         COND((&YN = 'Y') *OR (&OK = 'N')) THEN(GOTO +
                          CMDLBL(ENDCLPGM)) /* &ok returned from +
                          CALL */
             ENDDO
         /*----------------------------------------------------------*/
         /*        GET .TRN FILE                                     */
         /*----------------------------------------------------------*/
 TRN:        CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(QTEMP/SALOG) MBR(*ALL)
             MONMSG     MSGID(CPF0000)
             CHGVAR     VAR(&EXT) VALUE('.TRN')

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/NETDRIVE/POS/' *TCAT +
                          'SA' *TCAT &STR# *TCAT &EXT)
             CHGVAR     VAR(&ASLFM) +
                          VALUE('/qsys.lib/QTEMP.lib/SALOG.file/' +
                          *TCAT &MBR *TCAT '.mbr')

             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             SNDPGMMSG  MSG('RETRIEVING' *BCAT &RSDIF *BCAT 'TO' +
                          *BCAT &ASLFM) TOPGMQ(*SAME)
             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OK)
             DLTOVR     FILE(*ALL)

         /*----------------------------------------------------------*/
             IF         COND(&OK = 'Y') THEN(DO)
             CALL       PGM(PROCSALOG) PARM(&STR# &DATE &MBR &EXT +
                          &OK &YN)
             IF         COND((&YN = 'Y') *OR (&OK = 'N')) THEN(GOTO +
                          CMDLBL(ENDCLPGM))
             ENDDO

         /*----------------------------------------------------------*/
         /*        GET .001 THRU .007 FILE                           */
         /*----------------------------------------------------------*/
 LOOP:       CHGVAR     VAR(&COUNT@) VALUE(&COUNT#)
             CHGVAR     VAR(&EXT) VALUE('.' *TCAT &COUNT@)
             CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(QTEMP/SALOG) MBR(*ALL)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/NETDRIVE/POS/' *TCAT +
                          'SA' *TCAT &STR# *TCAT &EXT)
             CHGVAR     VAR(&ASLFM) +
                          VALUE('/qsys.lib/QTEMP.lib/SALOG.file/' +
                          *TCAT &MBR *TCAT '.mbr')

             CALL       PGM(FTP#CRT) PARM(&FTPTYP &RSSYS &ASLFM +
                          &RSDIF &RSPRF &RSPWD &BIN)

             SNDPGMMSG  MSG('RETRIEVING' *BCAT &RSDIF *BCAT 'TO' +
                          *BCAT &ASLFM) TOPGMQ(*SAME)
             OVRDBF     FILE(INPUT) TOFILE(QTEMP/FTPCMD)
             OVRDBF     FILE(OUTPUT) TOFILE(QTEMP/FTPLOG)
             FTP        RMTSYS(&RSSYS)
             CALL       PGM(FTP#CHK) PARM(&RSFIL &OK)
             DLTOVR     FILE(*ALL)

         /*----------------------------------------------------------*/
             IF         COND(&OK = 'Y') THEN(DO)
             CALL       PGM(PROCSALOG) PARM(&STR# &DATE &MBR &EXT +
                          &OK &YN)
             IF         COND((&YN = 'Y') *OR (&OK = 'N')) THEN(GOTO +
                          CMDLBL(ENDCLPGM))
             CHGVAR     VAR(&COUNT#) VALUE(&COUNT# + 1)
             GOTO       CMDLBL(LOOP)
             ENDDO
 ENDCLPGM:   ENDPGM
