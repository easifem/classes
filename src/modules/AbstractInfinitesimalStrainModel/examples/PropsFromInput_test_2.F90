!> author: Shion Shimizu
! date: 2026-11-26
! summary: Convert the values of the inputs at a point to props
!
! An input of three values fills three parameters with the default
! `PropsFromInput`; an input that is not given gives three zeros.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: VectorTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the vector input given and not given
BLOCK
  TYPE(VectorTestModel_) :: obj
  REAL(DFP) :: vals(5), props(5)
  LOGICAL(LGT) :: isGiven(3), isok

  vals = [100.0_DFP, 60.0_DFP, math%one, math%two, math%three]
  isGiven = [.TRUE., .TRUE., .TRUE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. vals), &
          "PropsFromInput: values in order")

  isGiven(3) = .FALSE.
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok)
  CALL OK(isok .AND. ALL(props(1:2) .EQ. vals(1:2)) .AND. &
          ALL(props(3:5) .EQ. math%zero), &
          "PropsFromInput: zeros for the vector not given")
END BLOCK
END PROGRAM main
