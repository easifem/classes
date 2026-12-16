!> author: Shion Shimizu
! date: 2026-11-25
! summary: Plastic parameters from their inputs
!
! Each plastic parameter takes its given value, or zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: one given, one not
BLOCK
  TYPE(PlasticTestModel_) :: obj
  REAL(DFP) :: props(2)
  LOGICAL(LGT) :: isok

  obj%hasHardening = .TRUE.
  CALL obj%PlasticPropsFromInput(vals=[math%two, 5.0_DFP], &
                                 isGiven=[.TRUE., .FALSE.], props=props, &
                                 isok=isok)
  CALL OK(isok .AND. ABS(props(1) - math%two) .LT. tol .AND. &
          ABS(props(2)) .LT. tol, "PlasticPropsFromInput: values")
END BLOCK
END PROGRAM main
