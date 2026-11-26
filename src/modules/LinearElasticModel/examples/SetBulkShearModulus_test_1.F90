!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the elastic block from K and G
!
! The elastic block is `[bulkModulus, shearModulus]`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the elastic block is [K, G]
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 2, "SetBulkShearModulus: two parameters")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol, "SetBulkShearModulus: K")
  CALL OK(ABS(props(2) - 60.0_DFP) .LT. tol, "SetBulkShearModulus: G")
  CALL OK(obj%isInitiated(), "SetBulkShearModulus: initiated")
END BLOCK
END PROGRAM main
