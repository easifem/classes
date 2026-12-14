!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate isotropic plane-stress and plane-strain models
!
! Both models use E = 2.5 and nu = 0.25. In 2D the matrix C is 3 by 3,
! with rows xx, yy, xy.
!
! - Plane strain: C(1,1) = 3, C(1,2) = 1, C(3,3) = 1.
! - Plane stress: C(1,1) = E / (1 - nu**2) = 8/3,
!   C(1,2) = nu * C(1,1) = 2/3, C(3,3) = G = 1.
!
! The tests check the flag, nc = 3 and the entries of C for each case.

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

CALL e%SetQuietMode(math%yes)

! Test 1: plane strain
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                    isPlaneStrain=math%yes, youngsModulus=2.5_DFP, &
                    poissonRatio=0.25_DFP)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(obj%isPlaneStrain(), "plane strain: flag")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "plane strain: nc = 3")
  CALL OK(ABS(C(1, 1) - 3.0_DFP) .LT. tol, "plane strain: C(1,1)")
  CALL OK(ABS(C(1, 2) - 1.0_DFP) .LT. tol, "plane strain: C(1,2)")
  CALL OK(ABS(C(3, 3) - 1.0_DFP) .LT. tol, "plane strain: C(3,3)")
END BLOCK

! Test 2: plane stress
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                    isPlaneStress=math%yes, youngsModulus=2.5_DFP, &
                    poissonRatio=0.25_DFP)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(obj%isPlaneStress(), "plane stress: flag")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "plane stress: nc = 3")
  CALL OK(ABS(C(1, 1) - 8.0_DFP / 3.0_DFP) .LT. tol, &
          "plane stress: C(1,1)")
  CALL OK(ABS(C(1, 2) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "plane stress: C(1,2)")
  CALL OK(ABS(C(3, 3) - 1.0_DFP) .LT. tol, "plane stress: C(3,3)")
END BLOCK

END PROGRAM main
