!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the default parameters
!
! `SetDefaultProps` stores the parameters as they are.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the parameters are stored as given
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetDefaultProps(props=[80.0_DFP, 30.0_DFP])
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 2, "SetDefaultProps: size")
  CALL OK(ABS(props(1) - 80.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 30.0_DFP) .LT. tol, "SetDefaultProps: values")
END BLOCK
END PROGRAM main
