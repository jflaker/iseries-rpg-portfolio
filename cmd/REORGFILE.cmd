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
     /* -------------------------------------------------------- */
             CMD        PROMPT('Reorganize Physical File')
             PARM       KWD(FILE) TYPE(FILE) MIN(1) PROMPT('File +
                          name:')

 FILE:       QUAL       TYPE(*NAME) LEN(10)
             QUAL       TYPE(*NAME) LEN(10) PROMPT('Library name:')
