!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a plane surface
!
! Display writes msg, the surface tag, the outer loop, the number and
! capacity of inner loops, and each inner loop. The test writes to a
! scratch file and checks that the message is the first line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopPointer_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_) :: outerloop
TYPE(GmshCurveLoopPointer_) :: innerloops(0)

CALL e%SetQuietMode(math%yes)

CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                        reorient=.FALSE.)
CALL obj%Initiate(outerloop=outerloop, innerloops=innerloops, &
                  indx=3_I4B)

! Test 1: the message is written first
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="plane surface", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
  CALL OK(ios .EQ. 0 .AND. INDEX(line, "plane surface") .GT. 0, &
          "first line is the message")
  CLOSE (unitno)
END BLOCK

! Display on screen
CALL obj%Display(msg="plane surface")

END PROGRAM main
