!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the plastic parameters of a point
!
! A positive yield stress and no softening are valid; the messages name
! the reason otherwise.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: valid, zero yield stress, softening
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidatePlasticProps(props=[math%two, math%three, math%zero], &
                                isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidatePlasticProps: valid")

  CALL obj%ValidatePlasticProps(props=[math%zero, math%zero, math%zero], &
                                isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "yieldStress") .GT. 0, &
          "ValidatePlasticProps: yield stress")

  CALL obj%ValidatePlasticProps(props=[math%two, -math%three, math%one], &
                                isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "softening") .GT. 0, &
          "ValidatePlasticProps: softening")
END BLOCK
END PROGRAM main
