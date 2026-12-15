     F********************************************************************
     F*  Program:      PRGftbaud                                         |
     F*  Name:         Purge FTbaudpf file                                 |
     F*  Application:  Polling                                           |
     F*  Written By:   Jeff FlaKer                                       |
     F*  Date Written: |09|25|2000|                                      |
     D********************************************************************
     Disodate          s               D   datfmt(*iso)
     Dnewiso           s               D   datfmt(*iso)
     Dmdydate          s               D   datfmt(*usa)
     C********************************************************************
     C* FIRST TIME ROUTINE
     C********************************************************************
     C     *usa          MOVE      *date         mdydate
     C                   Eval      isodate=mdydate
     C     isodate       SubDur    7:*D          Newiso
     C                   move      newiso        compdt            8 0
     C********************************************************************
     C* MAIN PROGRAM
     C********************************************************************
     C/EXEC SQL
     C+ DELETE FROM FTBAUDPF WHERE FTDATE < :COMPDT
     C/END-EXEC
     C********************************************************************
     C                   SETON                                        LR
     C                   RETURN
