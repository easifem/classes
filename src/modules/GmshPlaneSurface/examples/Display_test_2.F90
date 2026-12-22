!> author: Shion Shimizu
! date: 2026-12-22
! summary: Display writes every line to the given unit
!
! Display writes msg, the id, the outer loop, innerloopsSize,
! innerloopsCapacity and each inner loop to unitno. The test writes a
! surface with one inner loop to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_) :: outerloop, hole

CALL e%SetQuietMode(math%yes)

CALL outerloop%Initiate(curveId=[1, 2, 3, 4], indx=1_I4B, &
                        reorient=math%no)
CALL hole%Initiate(curveId=[5, 6, 7], indx=2_I4B, reorient=math%no)
CALL obj%SetOuterloop(outerloop=outerloop)
CALL obj%AddInnerloop(innerloop=hole)

! Test 1: all lines go to the file
BLOCK
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg="plane surface", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  txt = ""
  DO ii = 1, SIZE(lines)
    txt = txt//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO

  CALL OK(INDEX(txt, "plane surface") .GT. 0, "msg")
  CALL OK(INDEX(txt, "outerloop:") .GT. 0, "outer loop")
  CALL OK(INDEX(txt, "innerloopsSize:") .GT. 0, "innerloopsSize")
  CALL OK(INDEX(txt, "innerloopsCapacity:") .GT. 0, &
          "innerloopsCapacity")
  CALL OK(INDEX(txt, "innerloops(1):") .GT. 0, "inner loop 1")
END BLOCK

END PROGRAM main
