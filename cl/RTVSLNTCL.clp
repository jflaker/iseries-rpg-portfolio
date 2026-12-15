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

             DCL        VAR(&YY) TYPE(*CHAR) LEN(2)
             DCL        VAR(&MMDD) TYPE(*CHAR) LEN(4)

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
             DCL        VAR(&MSGTYPE) TYPE(*CHAR) LEN(3) VALUE('MSG')
             DCL        VAR(&TEXT) TYPE(*CHAR) LEN(55)
             DCL        VAR(&EXT) TYPE(*CHAR) LEN(4)

             DCL        VAR(&UPLDFILE) TYPE(*CHAR) LEN(10)
             DCL        VAR(&SFILE) TYPE(*CHAR) LEN(2)
             DCL        VAR(&SEQNUM4) TYPE(*CHAR) LEN(4)
             DCL        VAR(&SEQNUM) TYPE(*CHAR) LEN(9)

             DCL        VAR(&$CR) TYPE(*CHAR) LEN(2) VALUE(X'0D')
             DCL        VAR(&DOCD) TYPE(*CHAR) LEN(44)
             DCL        VAR(&MSG) TYPE(*CHAR) LEN(500)
             DCL        VAR(&PGMERR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DSTD) TYPE(*CHAR) LEN(40)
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
         /*        GET NETDRIVE/ARCHIVE/YYMMDD                       */
         /*----------------------------------------------------------*/
             CHGVAR     VAR(&UPLDFILE) VALUE('UPLDSA')
             CHGVAR     VAR(&SFILE) VALUE('SA')

 ARCHIVE:    CLRPFM     FILE(QTEMP/FTPCMD)
             MONMSG     MSGID(CPF0000)
             CLRPFM     FILE(QTEMP/FTPLOG)
             MONMSG     MSGID(CPF0000)
             RMVM       FILE(QTEMP/SALOG) MBR(*ALL)
             MONMSG     MSGID(CPF0000)

             OVRDBF     FILE(FTPCMD) TOFILE(QTEMP/FTPCMD)
             CHGVAR     VAR(&RSDIF) VALUE('/NETDRIVE/ARCHIVE/' *TCAT +
                          %SST(&DATE 5 2) *TCAT %SST(&DATE 1 4) +
                          *TCAT '/' *TCAT &SFILE *TCAT &STR# *TCAT +
                          '.NEW')
             CHGVAR     VAR(&ASLFM) VALUE('/qsys.lib/FTPLIB.lib/' +
                          *TCAT &UPLDFILE *TCAT '.file/' *TCAT &MBR +
                          *TCAT '.mbr')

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

             IF         COND(&SFILE = 'SU') THEN(DO)
             CRTPF      FILE(FTPLIB/&MBR) RCDLEN(5)
             MONMSG     MSGID(CPF0000)

 SND_SLSMSG: CHGVAR     VAR(&PGMERR) VALUE('LATE SALES')
             CHGVAR     VAR(&DSTD) VALUE('LATE SALES')
             CHGVAR     VAR(&DOCD) VALUE('LATE SALES' *BCAT &STR#)
             CHGVAR     VAR(&MSG) VALUE('LATE SALES........:' *CAT +
                          &$CR *CAT '        STORE' *BCAT &STR# +
                          *TCAT ';    DATE' *BCAT &DATE *CAT &$CR +
                          *CAT 'Have been uploaded. They will be +
                          available for review in approx. 10 Minutes.')
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)

             CHGVAR     VAR(&TEXT) VALUE('Sales retrieved from' +
                          *BCAT &EXT *BCAT 'file')
             CALL       PGM(RCVNWSCLA) PARM(&RSSYS &MSGTYPE &TEXT)

             GOTO       CMDLBL(ENDCLPGM)
             ENDDO

             CHGVAR     VAR(&UPLDFILE) VALUE('UPLDSU')
             CHGVAR     VAR(&SFILE) VALUE('SU')
             GOTO       CMDLBL(ARCHIVE)
             ENDDO

             ELSE       CMD(DO)
             CHGVAR     VAR(&PGMERR) VALUE('RTVSLS_ERR')
             CHGVAR     VAR(&DSTD) VALUE('RETRIEVE SALES ERROR')
             CHGVAR     VAR(&DOCD) VALUE('RETRIEVE SALES +
                          ERROR-Store' *BCAT &STR#)
             CHGVAR     VAR(&MSG) VALUE('Retrieve Sales Error:' *CAT +
                          &$CR *CAT '        STORE' *BCAT &STR# +
                          *TCAT ';    DATE' *BCAT &DATE *CAT &$CR +
                          *CAT 'No sales have been uploaded.')
             CALL       PGM(DSTMSGR) PARM(&PGMERR &DSTD &MSG &DOCD)
             ENDDO
         /*----------------------------------------------------------*/
 ENDCLPGM:   ENDPGM
