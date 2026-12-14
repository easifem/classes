!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the compliance matrix of a linear elastic model
!
! GetInvC copies the nc by nc compliance matrix (the inverse of C)
! into invC and returns nc in nrow and ncol. The model is isotropic
! 3D, with E = 2.5 and nu = 0.25.
!
! The tests check that:
!
! - nrow = ncol = 6,
! - invC(1,1) = 1/E = 0.4, invC(1,2) = -nu/E = -0.1, invC(4,4) = 1/G = 1,
! - GetC times GetInvC is the identity.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LinearElasticModel_) :: obj
REAL(DFP) :: C(6, 6), invC(6, 6), eye6(6, 6)
INTEGER(I4B) :: nrow, ncol, ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)

CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)

! Test 1: size
CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "size 6 by 6")

! Test 2: entries
CALL OK(ABS(invC(1, 1) - 0.4_DFP) .LT. tol, "invC(1,1)")
CALL OK(ABS(invC(1, 2) + 0.1_DFP) .LT. tol, "invC(1,2)")
CALL OK(ABS(invC(4, 4) - 1.0_DFP) .LT. tol, "invC(4,4)")

! Test 3: C * invC = I
CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
eye6 = 0.0_DFP
DO ii = 1, 6
  eye6(ii, ii) = 1.0_DFP
END DO
CALL OK(ALL(ABS(MATMUL(C, invC) - eye6) .LT. tol), "C * invC = I")

CALL obj%DEALLOCATE()
END PROGRAM main
