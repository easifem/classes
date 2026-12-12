!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNSDFromID function of CoordOpt_Class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetNSDFromID
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: one dimensional options give nsd = 1
BLOCK
  CALL OK(GetNSDFromID(TypeCoordOpt%oneD_H) .EQ. 1, &
          "GetNSDFromID: oneD_H")
  CALL OK(GetNSDFromID(TypeCoordOpt%oneD_V) .EQ. 1, &
          "GetNSDFromID: oneD_V")
END BLOCK

! Test 2: two dimensional options give nsd = 2
BLOCK
  CALL OK(GetNSDFromID(TypeCoordOpt%twoD) .EQ. 2, &
          "GetNSDFromID: twoD")
  CALL OK(GetNSDFromID(TypeCoordOpt%twoD_Axisym) .EQ. 2, &
          "GetNSDFromID: twoD_Axisym")
  CALL OK(GetNSDFromID(TypeCoordOpt%planeStress) .EQ. 2, &
          "GetNSDFromID: planeStress")
  CALL OK(GetNSDFromID(TypeCoordOpt%planeStrain) .EQ. 2, &
          "GetNSDFromID: planeStrain")
END BLOCK

! Test 3: the other options give nsd = 3
BLOCK
  CALL OK(GetNSDFromID(TypeCoordOpt%threeD) .EQ. 3, &
          "GetNSDFromID: threeD")
  CALL OK(GetNSDFromID(TypeCoordOpt%cartesian) .EQ. 3, &
          "GetNSDFromID: cartesian")
  CALL OK(GetNSDFromID(TypeCoordOpt%cylinderical) .EQ. 3, &
          "GetNSDFromID: cylinderical")
  CALL OK(GetNSDFromID(TypeCoordOpt%spherical) .EQ. 3, &
          "GetNSDFromID: spherical")
  CALL OK(GetNSDFromID(-1) .EQ. 3, &
          "GetNSDFromID: unknown id")
END BLOCK

END PROGRAM main
