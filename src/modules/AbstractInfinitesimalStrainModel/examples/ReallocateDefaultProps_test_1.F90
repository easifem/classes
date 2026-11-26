!> author: Shion Shimizu
! date: 2026-11-23
! summary: Allocate the default parameters
!
! The first call allocates GetTotalProps zeros. A later call keeps
! the values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the first call allocates GetTotalProps zeros
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%ReallocateDefaultProps()
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. obj%GetTotalProps(), &
          "ReallocateDefaultProps: size")
  CALL OK(ALL(ABS(props) .LT. tol), "ReallocateDefaultProps: zeros")
END BLOCK

! Test 2: a later call keeps the values
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%ReallocateDefaultProps()
  props = obj%GetDefaultProps()

  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol, &
          "ReallocateDefaultProps: values kept")
END BLOCK
END PROGRAM main
