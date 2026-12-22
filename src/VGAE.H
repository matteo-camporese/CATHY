C  (VGAE) van Genuchten-Mualem with air-entry value (Ippisch, Vogel and
C  Bastian 2006; Vogel et al. 2001). Active only for IVGHU=0 with
C  -1 < HUPSIA < 0 (HUPSIA = air-entry head hs, m). Se and Kr are the
C  classic curves rescaled so that Se(hs) = Kr(hs) = 1 and both are 1 for
C  psi >= hs: removes the infinite dKr/dpsi at saturation for n < 2.
      LOGICAL VGAEON
      REAL*8  VGHS,VGSC(NMAX),VGKC(NMAX)
      COMMON /VGAE/ VGHS,VGSC,VGKC,VGAEON
