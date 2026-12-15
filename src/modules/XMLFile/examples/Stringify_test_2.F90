!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Stringify with onlyContent for a tag without content
!
! With onlyContent and no content, Stringify returns an empty string.
! Write then writes only the end record.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetName(String("a"))

! Test 1: the result is allocated and empty
BLOCK
  CHARACTER(:), ALLOCATABLE :: ans

  ans = obj%Stringify(onlyContent=math%yes)
  CALL OK(ALLOCATED(ans), "Stringify (no content): allocated")
  CALL OK(LEN(ans) .EQ. 0, "Stringify (no content): empty")
  ans = obj%Stringify(onlyContent=math%yes, isContentIndented=math%yes)
  CALL OK(LEN(ans) .EQ. 0, "Stringify (no content, indented): empty")
END BLOCK

! Test 2: Write writes the end record only
BLOCK
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%WRITE(unitNo=unitNo, onlyContent=math%yes, endRecord="!")
  REWIND (unitNo)
  READ (unitNo, "(A)") line
  CLOSE (unitNo)
  CALL OK(line .EQ. "!", "Write (no content): end record only")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
