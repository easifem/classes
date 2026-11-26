!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elastic compliance of the default parameters, orthotropic
!
! GetInvC is the inverse of GetC in 3D, in plane strain and in plane
! stress.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]
CHARACTER(*), PARAMETER :: names(3) = [CHARACTER(12) :: "3D", &
                                       "plane strain", "plane stress"]

INTEGER(I4B) :: icase

CALL e%SetQuietMode(math%yes)

! Test 1: C invC = I in each case
DO icase = 1, 3
  BLOCK
    TYPE(LinearElasticModel_) :: obj
    REAL(DFP) :: C(6, 6), invC(6, 6)
    INTEGER(I4B) :: nrow, ncol, nrowInv, ncolInv

    CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
    CALL obj%SetDefaultProps(cons)
    IF (icase .EQ. 2) CALL obj%SetPlaneStrain(.TRUE.)
    IF (icase .EQ. 3) CALL obj%SetPlaneStress(.TRUE.)

    CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
    CALL obj%GetInvC(invC=invC, nrow=nrowInv, ncol=ncolInv)

    CALL OK(nrowInv .EQ. nrow .AND. ncolInv .EQ. ncol, &
            "GetInvC: size, "//TRIM(names(icase)))
    CALL OK(MAXVAL(ABS(MATMUL(C(1:nrow, 1:ncol), &
                              invC(1:nrow, 1:ncol)) - &
                       Identity(nrow))) .LT. tol, &
            "GetInvC: inverse, "//TRIM(names(icase)))
  END BLOCK
END DO

CONTAINS

! identity of size n
FUNCTION Identity(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n, n)
  INTEGER(I4B) :: ii

  ans = math%zero
  DO ii = 1, n
    ans(ii, ii) = math%one
  END DO
END FUNCTION Identity

END PROGRAM main
