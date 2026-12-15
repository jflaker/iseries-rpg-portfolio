             PGM        PARM(&FILE@)
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : POLLSETUPC                        */
         /*                                                          */
         /*   DATE WRITTEN       : |10|03|2000                       */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : POLL SETUP                        */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&FILE@) TYPE(*CHAR) LEN(3)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             MONMSG     MSGID(CPF0000)
         /*----------------------------------------------------------*/

             CRTDUPOBJ  OBJ(POLLSTR) FROMLIB(LNTPROD) OBJTYPE(*FILE) +
                          TOLIB(POLLLIB) NEWOBJ('POLL' *TCAT &FILE@)

             CLRPFM     FILE(POLLLIB/('POLL' *TCAT &FILE@))
         /*----------------------------------------------------------*/

 ENDCLPGM:   ENDPGM
