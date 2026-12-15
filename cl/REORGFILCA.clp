             PGM        PARM(&WHAT &PF &LIB &MBR &LF &LLIB &LMBR +
                          &LIBNAM &FILNAM)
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
             DCL        VAR(&WHAT) TYPE(*CHAR) LEN(3)
             DCL        VAR(&FILNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LIBNAM) TYPE(*CHAR) LEN(10)
             DCL        VAR(&PF) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LIB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&MBR) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LF) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LLIB) TYPE(*CHAR) LEN(10)
             DCL        VAR(&LMBR) TYPE(*CHAR) LEN(10)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'LFM') THEN(DSPFD +
                          FILE(&LLIB/&LF) TYPE(*MBRLIST) +
                          OUTPUT(*OUTFILE) OUTFILE(&LIBNAM/&FILNAM) +
                          OUTMBR(*FIRST *ADD))
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'RMV') THEN(DO)
             RMVM       FILE(&LLIB/&LF) MBR(*ALL)
             MONMSG     MSGID(CPF0000)
             ENDDO
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'ORG') THEN(DO)
             RGZPFM     FILE(&LIB/&PF) MBR(&MBR)
             MONMSG     MSGID(CPF2981)
             ENDDO
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'ADD') THEN(DO)
             CHGLF      FILE(&LLIB/&LF) MAINT(*IMMED)
             MONMSG     MSGID(CPF0000)

             DLCOBJ     OBJ((&LIB/&PF *FILE *EXCL &MBR))
             MONMSG     MSGID(CPF0000)

             SBMJOB     CMD(CALL PGM(REORGFILCB) PARM(&LF &LLIB +
                          &LMBR &PF &LIB &MBR)) JOB('AD_' *CAT +
                          %SST(&LF 1 7)) JOBD(LNTJOBD) JOBQ(PRIORITY)
             ENDDO
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'LDB') THEN(DSPDBR +
                          FILE(&LIB/&PF) OUTPUT(*OUTFILE) +
                          OUTFILE(&LIBNAM/&FILNAM) OUTMBR(*FIRST +
                          *ADD) MBR(&MBR))
         /*----------------------------------------------------------*/
             IF         COND(&WHAT *EQ 'DBJ') THEN(DO)
             DSPFD      FILE(&LLIB/&LF) TYPE(*MBR) OUTPUT(*OUTFILE) +
                          OUTFILE(&LIBNAM/&FILNAM) OUTMBR(*FIRST *ADD)
             OVRDBF     FILE(QADFMBR) TOFILE(&LIBNAM/&FILNAM) +
                          OVRSCOPE(*JOB)
             ENDDO

 ENDCLPGM:   ENDPGM
