C
C**************************  FVGSE *************************************
C
C  calculate effective saturation using van Genuchten 
C  characteristic equation
C
C***********************************************************************
C
      DOUBLE PRECISION FUNCTION FVGSE(PSI,INOD)
C
      IMPLICIT NONE
      INCLUDE 'CATHY.H'
      INTEGER  INOD
      REAL*8   BETA
      REAL*8   PSI
      INCLUDE 'SOILCHAR.H'
      INCLUDE 'VGAE.H'
C
C  (VGAE) curve with air entry: rescaled below VGHS, 1 above
      IF (VGAEON) THEN
         IF (PSI .LT. VGHS) THEN
            BETA=(ABS(PSI/VGPSAT(INOD)))**VGN(INOD)
            FVGSE=(ABS(1.0D0/(BETA+1.0D0))**VGM(INOD))/VGSC(INOD)
         ELSE
            FVGSE=1.0D0
         END IF
         RETURN
      END IF
      IF (PSI .LT. -1.0D-14) THEN
         BETA=(ABS(PSI/VGPSAT(INOD)))**VGN(INOD)
         FVGSE=ABS(1.0D0/(BETA+1.0D0))**VGM(INOD)
      ELSE
         FVGSE=1.0D0
      END IF
C
      RETURN
      END
