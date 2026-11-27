!> author: Shion Shimizu
! date: 2026-11-27
! summary: Parameters from the inputs, M from frictionAngle
!
! `frictionAngle` = 30 gives M = 6 sin / (3 - sin) = 1.2. You must give
! one of `criticalStateRatio` and `frictionAngle`, not both.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12

CALL e%SetQuietMode(math%yes)

! Test 1: M, frictionAngle, both, none
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: vals(12), props(11)
  LOGICAL(LGT) :: isGiven(12), isok

  vals = [0.2_DFP, 0.04_DFP, 1.3_DFP, math%one, 0.25_DFP, math%zero, &
          math%zero, 100.0_DFP, math%two, math%zero, math%zero, 30.0_DFP]
  isGiven = .TRUE.
  isGiven([6, 7, 10, 11, 12]) = .FALSE.
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                                 isok=isok)
  CALL OK(isok .AND. props(3) .EQ. 1.3_DFP .AND. props(5) .EQ. 0.25_DFP &
          .AND. props(9) .EQ. math%two, "PlasticPropsFromInput: M given")

  isGiven(3) = .FALSE.
  isGiven(12) = .TRUE.
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                                 isok=isok)
  CALL OK(isok .AND. ABS(props(3) - 1.2_DFP) .LT. tol, &
          "PlasticPropsFromInput: M from frictionAngle")

  isGiven(3) = .TRUE.
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                                 isok=isok)
  CALL OK(.NOT. isok, "PlasticPropsFromInput: both given")

  isGiven([3, 12]) = .FALSE.
  isGiven(5) = .FALSE.
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                                 isok=isok)
  CALL OK(.NOT. isok .AND. props(5) .EQ. 0.3_DFP, &
          "PlasticPropsFromInput: none given, default poissonRatio")
END BLOCK
END PROGRAM main
