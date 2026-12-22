!> author: Shion Shimizu
! date: 2026-12-22
! summary: Display of a GmshPhysicalGroup without tags
!
! A group that only got a name has no tags. Display prints the
! message, the id, the name and the dimension, and says that the tags
! are not allocated. After SetTags it prints the tags. The test writes
! to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a group with a name and no tags
BLOCK
  CALL obj%SetName(name="left")
  CALL WriteAndCheck(msg="no tags", allocatedText="FALSE", &
                     tag="no tags")
END BLOCK

! Test 2: a group with tags
BLOCK
  CALL obj%SetTags(tags=[4, 7])
  CALL WriteAndCheck(msg="with tags", allocatedText="TRUE", &
                     tag="with tags")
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
  CALL OK(INDEX(txt, "left") .GT. 0, tag//": name")
  CALL OK(INDEX(txt, "dim:") .GT. 0, tag//": dim")
  CALL OK(INDEX(txt, "tags allocated: "//allocatedText) .GT. 0, &
          tag//": tags allocated")
END SUBROUTINE WriteAndCheck

END PROGRAM main
