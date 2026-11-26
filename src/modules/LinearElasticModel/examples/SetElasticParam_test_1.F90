!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the elastic block from E and nu
!
! E = 150 and nu = 0.25 give K = 100 and G = 60.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: E = 150 and nu = 0.25 give K = 100 and G = 60
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetElasticParam(youngsModulus=150.0_DFP, &
                           poissonRatio=0.25_DFP)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 2, "SetElasticParam: two parameters")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol, "SetElasticParam: K")
  CALL OK(ABS(props(2) - 60.0_DFP) .LT. tol, "SetElasticParam: G")
  CALL OK(obj%isInitiated(), "SetElasticParam: initiated")
END BLOCK
END PROGRAM main
