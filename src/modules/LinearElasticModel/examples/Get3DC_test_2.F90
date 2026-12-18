!> author: Shion Shimizu
! date: 2026-12-18
! summary: The shear modulus can be given as G or as mu
!
! Get3DC, GetPlaneStrainC, GetPlaneStressC and GetC take the shear
! modulus as `G` or as `mu`, like GetYoungsModulus and GetPoissonRatio.
! The material is E = 2.5, nu = 0.25, so lambda = mu = 1 and K = 5/3.
!
! Each test gives (G, nu), (G, lambda) or (K, G) and checks that C is the
! same as with `mu` in place of `G`. No error is raised.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModelUtility, ONLY: Get3DC
USE LinearElasticModelUtility, ONLY: GetC
USE LinearElasticModelUtility, ONLY: GetPlaneStrainC
USE LinearElasticModelUtility, ONLY: GetPlaneStressC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: K = 5.0_DFP / 3.0_DFP
REAL(DFP) :: C(6, 6), C0(6, 6), D(3, 3), D0(3, 3)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: Get3DC with G and nu
CALL Get3DC(C=C0, mu=1.0_DFP, nu=0.25_DFP)
C = math%zero
CALL Get3DC(C=C, G=1.0_DFP, nu=0.25_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "Get3DC: G and nu")

! Test 2: Get3DC with lambda and G
C = math%zero
CALL Get3DC(C=C, lambda=1.0_DFP, G=1.0_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "Get3DC: lambda and G")

! Test 3: Get3DC with K and G
C = math%zero
CALL Get3DC(C=C, K=K, G=1.0_DFP)
CALL OK(ALL(ABS(C - C0) .LT. tol), "Get3DC: K and G")

! Test 4: GetPlaneStrainC with G and nu
CALL GetPlaneStrainC(C=D0, mu=1.0_DFP, nu=0.25_DFP)
D = math%zero
CALL GetPlaneStrainC(C=D, G=1.0_DFP, nu=0.25_DFP)
CALL OK(ALL(ABS(D - D0) .LT. tol), "GetPlaneStrainC: G and nu")

! Test 5: GetPlaneStressC with G and nu
CALL GetPlaneStressC(C=D0, mu=1.0_DFP, nu=0.25_DFP)
D = math%zero
CALL GetPlaneStressC(C=D, G=1.0_DFP, nu=0.25_DFP)
CALL OK(ALL(ABS(D - D0) .LT. tol), "GetPlaneStressC: G and nu")

! Test 6: GetC in 3D with G and nu
C = math%zero
CALL GetC(C=C, G=1.0_DFP, nu=0.25_DFP, nsd=3)
CALL OK(ALL(ABS(C - C0) .LT. tol), "GetC, nsd = 3: G and nu")

! Test 7: GetC in plane stress with G and nu
D = math%zero
CALL GetC(C=D, G=1.0_DFP, nu=0.25_DFP, nsd=2, isPlaneStrain=.FALSE.)
CALL OK(ALL(ABS(D - D0) .LT. tol), "GetC, plane stress: G and nu")

! Test 8: GetC in 1D gives E
D = math%zero
CALL GetC(C=D, G=1.0_DFP, nu=0.25_DFP, nsd=1)
CALL OK(ABS(D(1, 1) - 2.5_DFP) .LT. tol, "GetC, nsd = 1: E from G and nu")

! Test 9: no error was raised
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "no error")

CALL e%SetStopOnError(math%yes)

END PROGRAM main
