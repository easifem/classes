!> author: Shion Shimizu
! date: 2026-11-23
! summary: Copy of the default parameters
!
! The copy is empty before a method sets the parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: empty before the parameters are set
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  props = obj%GetDefaultProps()
  CALL OK(SIZE(props) .EQ. 0, "GetDefaultProps: empty")
END BLOCK

! Test 2: the values that are set
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 2, "GetDefaultProps: size")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol, "GetDefaultProps: values")
END BLOCK
END PROGRAM main
