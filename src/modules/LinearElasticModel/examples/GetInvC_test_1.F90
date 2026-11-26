!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic compliance of the default parameters
!
! The compliance is the inverse of the tangent of GetC, in 3D,
! in plane strain and in plane stress.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: 3D, plane strain and plane stress
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), invC(6, 6), eye(6, 6)
  INTEGER(I4B) :: nrow, ncol, mrow, mcol, ii, icase

  eye = math%zero
  DO ii = 1, 6
    eye(ii, ii) = math%one
  END DO

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  DO icase = 1, 3
    CALL obj%SetPlaneStrain(icase .EQ. 2)
    CALL obj%SetPlaneStress(icase .EQ. 3)
    CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
    CALL obj%GetInvC(invC=invC, nrow=mrow, ncol=mcol)
    CALL OK(nrow .EQ. mrow .AND. ncol .EQ. mcol .AND. &
            MAXVAL(ABS(MATMUL(C(1:nrow, 1:ncol), invC(1:mrow, 1:mcol)) &
                       - eye(1:nrow, 1:ncol))) .LT. tol, &
            "GetInvC: inverse of GetC")
  END DO
END BLOCK
END PROGRAM main
