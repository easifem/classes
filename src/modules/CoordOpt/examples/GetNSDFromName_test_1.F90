!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNSDFromName function of CoordOpt_Class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetNSDFromName
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names that start with 1D give nsd = 1
BLOCK
  CALL OK(GetNSDFromName("1D_H") .EQ. 1, "GetNSDFromName: 1D_H")
  CALL OK(GetNSDFromName("1D_V") .EQ. 1, "GetNSDFromName: 1D_V")
END BLOCK

! Test 2: two dimensional names give nsd = 2
BLOCK
  CALL OK(GetNSDFromName("2D") .EQ. 2, "GetNSDFromName: 2D")
  CALL OK(GetNSDFromName("AXISYM") .EQ. 2, "GetNSDFromName: AXISYM")
  CALL OK(GetNSDFromName("PLANE_STRESS") .EQ. 2, &
          "GetNSDFromName: PLANE_STRESS")
  CALL OK(GetNSDFromName("plane_strain") .EQ. 2, &
          "GetNSDFromName: lower case plane_strain")
END BLOCK

! Test 3: the other names give nsd = 3
BLOCK
  CALL OK(GetNSDFromName("3D") .EQ. 3, "GetNSDFromName: 3D")
  CALL OK(GetNSDFromName("CARTESIAN") .EQ. 3, &
          "GetNSDFromName: CARTESIAN")
  CALL OK(GetNSDFromName("SPHERICAL") .EQ. 3, &
          "GetNSDFromName: SPHERICAL")
END BLOCK

END PROGRAM main
