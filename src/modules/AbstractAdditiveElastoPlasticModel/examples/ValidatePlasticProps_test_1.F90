!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the plastic parameters
!
! The default accepts them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE PlasticTestModel_Class, ONLY: OwnElasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default
BLOCK
  TYPE(OwnElasticTestModel_) :: own
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL own%ValidatePlasticProps(props=[math%one, math%one], isok=isok, &
                                msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidatePlasticProps: default")
END BLOCK
END PROGRAM main
