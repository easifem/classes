!> author: Shion Shimizu
! date: 2026-12-22
! summary: Display of a GmshCurveLoop without curve ids
!
! A new loop has no curve ids. Display prints the message, the id and
! the reorient flag, and says that the curve ids are not allocated.
! After SetCurveId it prints the curve ids. The test writes to a text
! file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(GmshCurveLoop_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new loop
BLOCK
  CALL WriteAndCheck(msg="new loop", allocatedText="FALSE", &
                     tag="new loop")
END BLOCK

! Test 2: a loop with curve ids
BLOCK
  CALL obj%SetCurveId(curveId=[1, 2, 3])
  CALL WriteAndCheck(msg="set loop", allocatedText="TRUE", &
                     tag="set loop")
END BLOCK

CONTAINS

SUBROUTINE WriteAndCheck(msg, allocatedText, tag)
  CHARACTER(*), INTENT(IN) :: msg, allocatedText, tag
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg, unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  txt = ""
  DO ii = 1, SIZE(lines)
    txt = txt//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO

  CALL OK(INDEX(txt, msg) .GT. 0, tag//": msg")
  CALL OK(INDEX(txt, "indx:") .GT. 0, tag//": indx")
  CALL OK(INDEX(txt, "reorient:") .GT. 0, tag//": reorient")
  CALL OK(INDEX(txt, "curveId allocated: "//allocatedText) .GT. 0, &
          tag//": curveId allocated")
END SUBROUTINE WriteAndCheck

END PROGRAM main
