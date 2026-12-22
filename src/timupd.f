C
C**************************  TIMUPD ************************************
C
C  update TIME and time step size for the next time step
C
C***********************************************************************
C
      SUBROUTINE TIMUPD(TIMEP,TIME,DELTAT,DTMIN,DTMAX,TMAX,
     1                  DTMAGA,DTMAGM,DTREDS,DTREDM,DTGMIN,
     2                  ITER,ITUNS1,ITUNS2,NPRT,KPRT,TIMPRT)
C
      IMPLICIT  NONE
      INTEGER   ITER,ITUNS1,ITUNS2,NPRT,KPRT
      LOGICAL   DTGMIN
      REAL*8    TIMEP,TIME,DELTAT,DTMIN,DTMAX,TMAX
      REAL*8    DTMAGA,DTMAGM,DTREDS,DTREDM
      REAL*8    TIMPRT(*),TNEXT
C
      TIMEP=TIME
      IF (ITER .LT. ITUNS1) THEN
         DELTAT=DELTAT*DTMAGM + DTMAGA
         IF (DELTAT .GT. DTMAX) DELTAT=DTMAX
      END IF
      IF (ITER .GE. ITUNS2) THEN
         DELTAT=DELTAT*DTREDM - DTREDS
         IF (DELTAT .LT. DTMIN) DELTAT=DTMIN
      END IF
C
C  (TIMUPD) Force the next time step to land exactly on the next requested
C  detailed-output time, as is already done for TMAX.  In particular,
C  this allows discontinuities in atmospheric forcing to be placed at
C  output times without skipping part of a rain interval.
C
      TNEXT=TMAX
      IF (NPRT .GT. 0 .AND. KPRT .GE. 1 .AND.
     1    KPRT .LE. NPRT) THEN
         IF (TIMPRT(KPRT) .GT. TIME .AND.
     1       TIMPRT(KPRT) .LT. TNEXT) TNEXT=TIMPRT(KPRT)
      END IF
      IF ((TIME+DELTAT) .GE. TNEXT) THEN
         DELTAT=TNEXT - TIME
         TIME=TNEXT
      ELSE
         IF ((TIME+2*DELTAT) .GT. TNEXT)
     1      DELTAT=(TNEXT-TIME)/2
         TIME=TIME + DELTAT
      END IF
      IF (DELTAT .LE. DTMIN) THEN
         DTGMIN=.FALSE.
      ELSE
         DTGMIN=.TRUE.
      END IF
C
      RETURN
      END
