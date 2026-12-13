!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the elasticity matrix of a linear elastic model
!
! The type-bound GetC copies the nc by nc elasticity matrix into C and
! returns nc in nrow and ncol. C may be larger than nc by nc; only the
! leading block is written. The model is isotropic plane strain, with
! E = 2.5 and nu = 0.25.
!
! The tests check that:
!
! - nrow = ncol = 3,
! - C(1:3, 1:3) holds the plane-strain matrix,
! - the rest of a 6 by 6 C is not touched.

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
REAL(DFP) :: C(6, 6), expected(3, 3)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  isPlaneStrain=math%yes, youngsModulus=2.5_DFP, &
                  poissonRatio=0.25_DFP)

C = -1.0_DFP
CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

expected = RESHAPE([3.0_DFP, 1.0_DFP, 0.0_DFP, &
                    1.0_DFP, 3.0_DFP, 0.0_DFP, &
                    0.0_DFP, 0.0_DFP, 1.0_DFP], [3, 3])

! Test 1: size
CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "size 3 by 3")

! Test 2: values
CALL OK(ALL(ABS(C(1:3, 1:3) - expected) .LT. tol), "plane-strain C")

! Test 3: the rest is not touched
CALL OK(ALL(C(4:6, :) .EQ. -1.0_DFP) .AND. &
        ALL(C(1:3, 4:6) .EQ. -1.0_DFP), "rest of C untouched")

CALL obj%DEALLOCATE()
END PROGRAM main
