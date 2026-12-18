!> author: Shion Shimizu
! date: 2026-12-18
! summary: GetData of a model given as INTENT(IN)
!
! GetData only reads the model, so it can be called on a model that a
! routine receives as INTENT(IN). The routine ReadData below receives
! the model as CLASS(AbstractMaterialModel_), INTENT(IN). The program
! does not compile if GetData takes obj as INTENT(INOUT).
!
! The model is isotropic with E = 2.6 and nu = 0.3, so the data is
! [K, G] = [13/6, 1].

PROGRAM main
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(LinearElasticModel_) :: obj
REAL(DFP) :: DATA(21)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)

CALL obj%SetElasticParam(youngsModulus=2.6_DFP, poissonRatio=0.3_DFP)
CALL ReadData(obj, DATA, tsize)

! Test 1: data of a model given as INTENT(IN)
CALL OK(tsize .EQ. 2, "INTENT(IN): tsize")
CALL OK(ABS(DATA(1) - 13.0_DFP / 6.0_DFP) .LT. tol, "INTENT(IN): K")
CALL OK(ABS(DATA(2) - 1.0_DFP) .LT. tol, "INTENT(IN): G")

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE ReadData(model, DATA, tsize)
  CLASS(AbstractMaterialModel_), INTENT(IN) :: model
  REAL(DFP), INTENT(INOUT) :: DATA(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  CALL model%GetData(DATA=DATA, tsize=tsize)
END SUBROUTINE ReadData

END PROGRAM main
