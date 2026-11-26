!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameter data
!
! The data of a model are its default parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: SetData sets the default parameters
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetData(DATA=[80.0_DFP, 30.0_DFP])
  props = obj%GetDefaultProps()

  CALL OK(ABS(props(1) - 80.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 30.0_DFP) .LT. tol, "SetData: values")
END BLOCK
END PROGRAM main
