      *****************************************************************
      *****************************************************************
      *                                                               *
      *               |*COMPANY*                                     |*
      *                                                               *
      *****************************************************************
      *****************************************************************
      *   PROGRAM NAME..: CHKSODR                                    |*
      *   DATE CREATED..: 1/11/2003                                  |*
      *   WRITTEN BY....: Jeff Flaker                                |*
      *   DESCRIPTION...: Check when store did Start of Day          |*
      *   Not In POSSODPF>C = Store is closed, no start of day file   *
      *
      *         these status' termed as incoming values as
      *          compared to values in POSSODPF
      *        DATEIN  | TIMEIN   | Status
      *        'E'qual | 'E'qual  | 'E'qual
      *        'E'qual | 'B'efore | 'B'efore
      *        'E'qual | 'A'fter  | 'A'fter
      *        'B'efore|  ANY Val | 'B'efore
      *        'A'fter |  ANY Val | 'A'fter
      *
      *      IF TIME IS SENT AS 0...TIME COMPARISON IS NOT DONE
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      * * * * * * * * * * PROGRAM MODIFICATIONS LOG|* * * * * * * * * *
      * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
      *                                                               *
      *****************************************************************
     H TIMFMT(*HMS)
      *****************************************************************
     FPOSSODPF  IF   E           K DISK
      *****************************************************************
     d Store           s              4  0
     d DateIn          S              8  0
     d TimeIn          s              4  0
     d SODSTS          s              1

     D TMIN            S               T
     D TMSOD           S               T
     C*=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
     c     *entry        plist
     c                   parm                    Store
     c                   parm                    DateIn
     c                   parm                    TimeIn
     c                   parm                    SODSTS

     c                   eval      SODSTS = 'C'

     c     Store         chain     POSSODPF
      *-----------
     c                   if        %found  and DateIn  = SODDATE
     c                   eval      SODSTS  =  'E'
     c                   if        TimeIn > 0
     c                   exsr      TimeChk
     c                   endif
     c                   endif
      *---------------------------------------
     c                   if        %found  and DateIn  < SODDATE
     c                   eval      SODSTS  = 'B'
     c                   endif
      *---------------------------------------
     c                   if        %found  and DateIn  > SODDATE
     c                   eval      SODSTS  = 'A'
     c                   endif
      *---------------------------------------
     C                   eval      *inlr=*on
     C                   return
      *****************************************************************
      *   Check Time Relation
      *****************************************************************
     c     TimeChk       begsr
     C*
     C                   MOVEL     TIMEIN        #6D0              6 0
     C                   MOVE      #6D0          TMIN
     C*
     C                   MOVEL     SODTIME       #6D0
     C                   MOVE      #6D0          TMSOD
     C*
     C                   SUBDUR    15:*MN        TMIN
      *---------------------------------------
     c                   if        TMIN < TMSOD
     c                   eval      SODSTS = 'B'
     c                   endif
      *---------------------------------------
     c                   if        TMIN > TMSOD
     c                   eval      SODSTS = 'A'
     c                   endif
      *---------------------------------------
     c                   endsr
