             PGM        PARM(&FILELIB)
        /* -------------------------------------------------------- */
        /*        DATE WRITTEN        :  |05|11|2001|               */
        /*        WRITTEN BY          :  JEFF FLAKER                */
        /*        PROGRAM FUNCTION    :  VALIDITY CHECKER FOR       */
        /*                                REORGFILE                 */
        /*        INTERFACE SECTION:                                */
        /*    REORGFILC   - DRIVER CL                               */
        /*    REORGFILCA  - COMMAND CL                              */
        /*    REORGFILE   - CMD                                     */
        /*    REORGFILV   - VALIDITY CHECKER CL                     */
        /*    REORGFILR   - READ FILES, PASS INFO TO COMMAND CL     */
        /*    REORGPF     - KEEPING TRACK OF LF MEMBERS             */
        /* -------------------------------------------------------- */
        /*    DECLARE VARIABLES FOR USE IN PROGRAM                  */
        /* -------------------------------------------------------- */
        /*                                                          */
             DCL        VAR(&FILELIB) TYPE(*CHAR) LEN(20)
             DCL        VAR(&FILE) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LIB) TYPE(*CHAR) LEN(10)
        /* -------------------------------------------------------- */
        /*    VALIDATE COMMAND PARAMETERS                           */
        /* -------------------------------------------------------- */
        /*                                                          */
             CHGVAR     VAR(&FILE) VALUE(%SST(&FILELIB 1 10))
             CHGVAR     VAR(&LIB) VALUE(%SST(&FILELIB 11 10))
        /*                                                          */
             CHKOBJ     OBJ(&LIB) OBJTYPE(*LIB)
             MONMSG     MSGID(CPF9801 CPF9802) EXEC(DO)
             SNDPGMMSG  MSGID(CPD0006) MSGF(QCPFMSG) MSGDTA('0000 +
                          Library' *BCAT &LIB *TCAT 'not found.') +
                          MSGTYPE(*DIAG)
             SNDPGMMSG  MSGID(CPF0002) MSGF(QCPFMSG) MSGTYPE(*ESCAPE)
             ENDDO
        /*                                                          */
             CHKOBJ     OBJ(&LIB/&FILE) OBJTYPE(*FILE)
             MONMSG     MSGID(CPF9801 CPF9802) EXEC(DO)
             SNDPGMMSG  MSGID(CPD0006) MSGF(QCPFMSG) MSGDTA('0000 +
                          File' *BCAT &LIB *TCAT '/' *TCAT &FILE +
                          *BCAT 'not found.') MSGTYPE(*DIAG)
             SNDPGMMSG  MSGID(CPF0002) MSGF(QCPFMSG) MSGTYPE(*ESCAPE)
             ENDDO
        /*                                                          */
 END:        ENDPGM
