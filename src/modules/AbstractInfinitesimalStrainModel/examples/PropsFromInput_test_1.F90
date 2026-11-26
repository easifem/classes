!> author: Shion Shimizu
! date: 2026-11-24
! summary: Convert the values of the inputs at a point to props
!
! The default copies each given input to its parameter and sets the others
! to zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: K given, G not given
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: vals(2), props(2)
  LOGICAL(LGT) :: isGiven(2), isok
  CHARACTER(:), ALLOCATABLE :: msg

  vals = [100.0_DFP, 60.0_DFP]
  isGiven = [.TRUE., .FALSE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok, msg=msg)

  CALL OK(isok .AND. LEN(msg) .EQ. 0, "PropsFromInput: accepted")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol, "PropsFromInput: copied")
  CALL OK(ABS(props(2)) .LT. tol, "PropsFromInput: zero if not given")
END BLOCK
END PROGRAM main
