!> author: Shion Shimizu
! date: 2026-11-26
! summary: Plastic parameters from their inputs
!
! With the default, a plastic input of three values fills three plastic
! parameters. An input that is not given gives zeros.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PlasticTestModel_Class, ONLY: VectorPlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the vector given and not given
BLOCK
  TYPE(VectorPlasticTestModel_) :: obj
  REAL(DFP) :: vals(4), props(4)
  LOGICAL(LGT) :: isok

  vals = [math%two, 7.0_DFP, 8.0_DFP, 9.0_DFP]
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=[.TRUE., .TRUE.], &
                                 props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. vals), &
          "PlasticPropsFromInput: values in order")

  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=[.TRUE., .FALSE.], &
                                 props=props, isok=isok)
  CALL OK(isok .AND. props(1) .EQ. math%two .AND. &
          ALL(props(2:4) .EQ. math%zero), &
          "PlasticPropsFromInput: zeros for the vector not given")
END BLOCK
END PROGRAM main
