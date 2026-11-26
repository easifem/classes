!> author: Shion Shimizu
! date: 2026-11-23
! summary: Reference bulk and shear modulus
!
! The default gives the moduli of the elastic block.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the moduli of the elastic block
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: bulkModulus, shearModulus

  CALL obj%GetReferenceElasticParam(props=[100.0_DFP, 60.0_DFP], &
                                    bulkModulus=bulkModulus, &
                                    shearModulus=shearModulus)

  CALL OK(ABS(bulkModulus - 100.0_DFP) .LT. tol, &
          "GetReferenceElasticParam: K")
  CALL OK(ABS(shearModulus - 60.0_DFP) .LT. tol, &
          "GetReferenceElasticParam: G")
END BLOCK
END PROGRAM main
