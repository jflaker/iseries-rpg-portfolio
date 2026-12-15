             PGM        PARM(&FILELIB)
        /* -------------------------------------------------------- */
        /*        DATE WRITTEN        :  |05|11|2001|               */
        /*        WRITTEN BY          :  JEFF FLAKER                */
        /*        PROGRAM FUNCTION    :  REORGANIZE A FILE          */
        /*                                                          */
        /*        INTERFACE SECTION:                                */
        /*    REORGFILC   - DRIVER CL                               */
        /*    REORGFILCA  - COMMAND CL                              */
        /*    REORGFILE   - CMD                                     */
        /*    REORGFILV   - VALIDITY CHECKER CL                     */
        /*    REORGFILR   - READ FILES, PASS INFO TO COMMAND CL     */
        /*    REORGPF     - KEEPING TRACK OF LF MEMBERS             */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
             DCL        VAR(&FILELIB) TYPE(*CHAR) LEN(20)
             DCL        VAR(&FILE) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LIB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DBRFILA) TYPE(*CHAR) LEN(10)
             DCL        VAR(&DBRFILB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&MBRFIL) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOINFIL) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBLIB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&JOBNUM) TYPE(*CHAR) LEN(6)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             RTVJOBA    NBR(&JOBNUM)
             CHGVAR     VAR(&FILE) VALUE(%SST(&FILELIB 1 10))
             CHGVAR     VAR(&LIB) VALUE(%SST(&FILELIB 11 10))

             CHGVAR     VAR(&DBRFILA) VALUE('DBRA' *TCAT &JOBNUM)
             CHGVAR     VAR(&DBRFILB) VALUE('DBRB' *TCAT &JOBNUM)
             CHGVAR     VAR(&MBRFIL) VALUE('MBR' *TCAT &JOBNUM)
             CHGVAR     VAR(&JOINFIL) VALUE('JOIN' *TCAT &JOBNUM)
             CHGVAR     VAR(&JOBLIB) VALUE('LIB' *TCAT &JOBNUM)
             CRTLIB     LIB(&JOBLIB) TEXT('Reorg of file' *BCAT &LIB +
                          *TCAT '/' *TCAT &FILE)
             MONMSG     MSGID(CPF0000)

             CLRLIB     LIB(&JOBLIB)
             MONMSG     MSGID(CPF0000)

             CHGJOB     LOG(4 0 *SECLVL) LOGCLPGM(*YES)

 ALLOC:      ALCOBJ     OBJ((&LIB/&FILE *FILE *EXCL)) WAIT(30)
             MONMSG     MSGID(CPF0000) EXEC(DO)
             GOTO       CMDLBL(ALLOC)
             ENDDO
         /*----------------------------------------------------------*/
         /*  DISP DBR TO DBR-A FILE  & CRT DBRFILB FROM DBRFILA      */
         /*----------------------------------------------------------*/
             DSPDBR     FILE(&FILE) OUTPUT(*OUTFILE) +
                          OUTFILE(&JOBLIB/&DBRFILA) OUTMBR(*FIRST *ADD)

             CRTDUPOBJ  OBJ(&DBRFILA) FROMLIB(&JOBLIB) +
                          OBJTYPE(*FILE) TOLIB(&JOBLIB) +
                          NEWOBJ(&DBRFILB)
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/
         /*  DISP FILE DESCR (MEMBERLIST) TO MBRFIL                  */
         /*----------------------------------------------------------*/
             DSPFD      FILE(&FILE) TYPE(*MBRLIST) OUTPUT(*OUTFILE) +
                          OUTFILE(&JOBLIB/&MBRFIL) OUTMBR(*FIRST *ADD)
         /*----------------------------------------------------------*/
         /*  READ MBRFIL AND WRITE LFDBR TO DBRFILB                  */
         /*----------------------------------------------------------*/
             OVRDBF     FILE(QAFDMBR) TOFILE(&JOBLIB/&JOINFIL) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QADSPDBR) TOFILE(&JOBLIB/&DBRFILB) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QAFDMBRL) TOFILE(&JOBLIB/&MBRFIL) +
                          OVRSCOPE(*JOB)
             CALL       PGM(REORGFILR) PARM('LDB' &LIB &FILE &JOBLIB +
                          &DBRFILB)
             DLTOVR     FILE(*ALL) LVL(*JOB)
         /*----------------------------------------------------------*/
         /*  READ DBRFILB FOR JOINED LF'S WRITE TO JOIN FILE         */
         /*----------------------------------------------------------*/
             OVRDBF     FILE(QAFDMBR) TOFILE(&JOBLIB/&JOINFIL) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QADSPDBR) TOFILE(&JOBLIB/&DBRFILB) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QAFDMBRL) TOFILE(&JOBLIB/&MBRFIL) +
                          OVRSCOPE(*JOB)
             CALL       PGM(REORGFILR) PARM('DBJ' &LIB &MBRFIL +
                          &JOBLIB &JOINFIL)
             DLTOVR     FILE(*ALL) LVL(*JOB)
         /*----------------------------------------------------------*/
         /*  READ DBRA(PF'S LOGICALS) AND REMOVE *ALL MBRS           */
         /*----------------------------------------------------------*/
             OVRDBF     FILE(QAFDMBR) TOFILE(&JOBLIB/&JOINFIL) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QADSPDBR) TOFILE(&JOBLIB/&DBRFILA) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QAFDMBRL) TOFILE(&JOBLIB/&MBRFIL) +
                          OVRSCOPE(*JOB)
             CALL       PGM(REORGFILR) PARM('RMV' &LIB &FILE &JOBLIB +
                          &DBRFILA)
         /*----------------------------------------------------------*/
         /*  REORG PF MBRS, RESTORE FILE FOR PROD USE & ADD LFM BACK */
         /*----------------------------------------------------------*/
             CHGPF      FILE(&LIB/&FILE) MAINT(*REBLD)
             MONMSG     MSGID(CPF7304)

             CALL       PGM(REORGFILR) PARM('ORG' &LIB &FILE &JOBLIB +
                          &MBRFIL)
             DLTOVR     FILE(*ALL) LVL(*JOB)

             CHGPF      FILE(&LIB/&FILE) MAINT(*IMMED)
             MONMSG     MSGID(CPF0000)

             DLCOBJ     OBJ((&LIB/&FILE *FILE *EXCL))
         /*----------------------------------------------------------*/
         /*  ADD LFM BACK IN                                         */
         /*----------------------------------------------------------*/
             CPYF       FROMFILE(REORGPF) TOFILE(QTEMP/REORGPF) +
                          MBROPT(*REPLACE) CRTFILE(*YES)
             MONMSG     MSGID(CPF0000)

             CLRPFM     FILE(QTEMP/REORGPF)

             OVRDBF     FILE(REORGPF) TOFILE(QTEMP/REORGPF) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QAFDMBR) TOFILE(&JOBLIB/&JOINFIL) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QADSPDBR) TOFILE(&JOBLIB/&DBRFILB) +
                          OVRSCOPE(*JOB)
             OVRDBF     FILE(QAFDMBRL) TOFILE(&JOBLIB/&MBRFIL) +
                          OVRSCOPE(*JOB)
             CALL       PGM(REORGFILR) PARM('ADD' &LIB &FILE &JOBLIB +
                          &DBRFILB)

 ENDCLPGM:   DLTOVR     FILE(*ALL) LVL(*JOB)
             ENDPGM
