             PGM
         /*----------------------------------------------------------*/
         /*   PROGRAM ID SECTION : CHKDIALCL                         */
         /*                                                          */
         /*   DATE WRITTEN       : 03/21/2000                        */
         /*   WRITTEN BY         : JEFF FLAKER                       */
         /*   PROGRAM FUNCTION   : KEEP LNTDIALL3 ALIVE              */
         /*   INTERFACE SECTION  :                                   */
         /*----------------------------------------------------------*/
         /*        DECLARE VARIABLES                                 */
         /*----------------------------------------------------------*/
         /*                                                          */
             DCL        VAR(&CFGSTS) TYPE(*DEC) LEN(5 0)
         /*----------------------------------------------------------*/
         /*        MAIN PROGRAM                                      */
         /*----------------------------------------------------------*/
         /*                                                          */
             MONMSG     MSGID(CPF0000)

             RTVCFGSTS  CFGD(LINEASC) CFGTYPE(*LIN) STSCDE(&CFGSTS)
             IF         COND(&CFGSTS *EQ 60) THEN(GOTO +
                          CMDLBL(ENDCLPGM))
             ELSE       CMD(VRYCFG CFGOBJ(LINEASC) CFGTYPE(*LIN) +
                          STATUS(*OFF))

             CHKOBJ     OBJ(LNTDIALL3) OBJTYPE(*LIND)
             MONMSG     MSGID(CPF0000) EXEC(CALL PGM(DIALL3CL))
/*********************************************************************/
 TOP:        RTVCFGSTS  CFGD(LNTDIALL3) CFGTYPE(*LIN) STSCDE(&CFGSTS)
/***************************************************************/
             IF         COND((&CFGSTS = 0) *OR (&CFGSTS = 10)) +
                          THEN(GOTO CMDLBL(VARY_ON))
 /****************************************************************/
             IF         COND((&CFGSTS *GE 20) *AND (&CFGSTS < 66)) +
                          THEN(GOTO CMDLBL(ENDCLPGM))
 /****************************************************************/

 VARY_OFF:   VRYCFG     CFGOBJ(LNTDIALL3) CFGTYPE(*LIN) STATUS(*OFF)
             DLYJOB     DLY(20)

 VARY_ON:    VRYCFG     CFGOBJ(LNTDIALL3) CFGTYPE(*LIN) STATUS(*ON)
/********************************************************************/
             RTVCFGSTS  CFGD(*COMPANY*3) CFGTYPE(*CTL) STSCDE(&CFGSTS)
             IF         COND((&CFGSTS *NE 20) *AND (&CFGSTS *NE 60)) +
                          THEN(DO)
             VRYCFG     CFGOBJ(*COMPANY*3) CFGTYPE(*CTL) STATUS(*OFF)
             DLYJOB     DLY(20)
             VRYCFG     CFGOBJ(*COMPANY*3) CFGTYPE(*CTL) STATUS(*ON)
             ENDDO

 ENDCLPGM:   ENDPGM
