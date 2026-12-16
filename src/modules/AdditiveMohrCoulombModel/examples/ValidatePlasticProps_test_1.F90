!> author: Shion Shimizu
! date: 2026-11-27
! summary: Admissible plastic parameters
!
! `0 <= dilatancyAngle <= frictionAngle < 90` and `cohesion >= 0`.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: admissible and not admissible parameters
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 30.0_DFP, &
                                10.0_DFP], isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidatePlasticProps: admissible")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 30.0_DFP, &
                                40.0_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "ValidatePlasticProps: dilatancy above friction")
  CALL obj%ValidatePlasticProps(props=[5.0_DFP, math%zero, 90.0_DFP, &
                                10.0_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok, "ValidatePlasticProps: friction angle of 90")
  CALL obj%ValidatePlasticProps(props=[-math%one, math%zero, 30.0_DFP, &
                                10.0_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok, "ValidatePlasticProps: negative cohesion")
END BLOCK
END PROGRAM main
