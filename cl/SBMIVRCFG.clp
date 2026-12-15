             PGM        PARM(&STORE &IVR)
  /*----------------------------------------------------------*/
  /*   PROGRAM ID SECTION : SUBMIT SNDIVRCFG                  */
  /*                                                          */
  /*   DATE WRITTEN       : 11/18/2003                        */
  /*   WRITTEN BY         : JEFF FLAKER                       */
  /*   PROGRAM FUNCTION   : SEND/CREATE IVR FILE FOR STORES   */
  /*----------------------------------------------------------*/
  /*        DECLARE VARIABLES                                 */
  /*----------------------------------------------------------*/
             DCL        VAR(&STORE) TYPE(*CHAR) LEN(5)
             DCL        VAR(&IVR) TYPE(*CHAR) LEN(3)
  /*----------------------------------------------------------*/
  /*        MAIN PROGRAM                                      */
  /*----------------------------------------------------------*/
             SBMJOB     CMD(CALL PGM(SNDIVRCFG) PARM(&STORE &IVR)) +
                          JOB(SNDIVRCFG) JOBD(LNTJOBD) LOG(4 0 *NOLIST)
             ENDPGM
