C
C**************************  FVGDSE ************************************
C
C  calculate derivative of effective saturation with respect to pressure 
C  head using van Genuchten characteristic equation
C
C***********************************************************************
C
      DOUBLE PRECISION FUNCTION FVGDSE(PSI,INOD)
C
      IMPLICIT NONE
      INCLUDE 'CATHY.H'
      INTEGER  INOD
      REAL*8   BETA,B1,B1R
      REAL*8   PSI
      INCLUDE 'SOILCHAR.H'
      INCLUDE 'VGAE.H'
C
C  (VGAE) with air entry the curve is constant for PSI >= VGHS
      IF ((VGAEON .AND. PSI .LT. VGHS) .OR.
     1    (.NOT. VGAEON .AND. PSI .LT. -1.0D-14)) THEN
         BETA=(ABS(PSI/VGPSAT(INOD)))**VGN(INOD)
         B1=BETA+1.0D0
         B1R=1.0D0/B1
         FVGDSE=VGN1(INOD)*((ABS(PSI)**VGN1(INOD))/VGPSN(INOD))*
     1          (ABS(B1)**VGNR(INOD))*B1R*B1R
      ELSE
         FVGDSE=0.0D0
      END IF
C
C  (VGAE) rescaling of the classic derivative
      IF (VGAEON) THEN
         IF (PSI .LT. VGHS) THEN
            FVGDSE=FVGDSE/VGSC(INOD)
         ELSE
            FVGDSE=0.0D0
         END IF
      END IF
      RETURN
      END
