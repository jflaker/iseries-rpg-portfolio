             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION :                                   */
         /*                                                          */
         /*   DATE WRITTEN       :  |04|24|2000|                     */
         /*   WRITTEN BY         :  JEFFREY FLAKER                   */
         /*   PROGRAM FUNCTION   :  FIND VALID STORE NUMBERS         */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&STRNUM) TYPE(*CHAR) LEN(5)
             DCLF       FILE(INPIPL)

         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
 READ:       RCVF
             MONMSG     MSGID(CPF0000) EXEC(GOTO CMDLBL(ENDCLPGM))
             CHGVAR     VAR(&STRNUM) VALUE(&INSTOR)
             CALL       PGM(DLTSAVSPLF) PARM(&STRNUM)
             GOTO       CMDLBL(READ)
 ENDCLPGM:   ENDPGM
