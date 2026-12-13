!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Move a msh file to the line after the $Elements tag
!
! GotoTag reads the file line by line until it finds `$Elements`.
! The next line read from the file is the header of the section.
! If the tag is missing, error is -2. If the file is not open,
! error is -1. The error cases turn off stop-on-error first.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshElements_) :: obj
TYPE(TxtFile_) :: mshFile

CALL e%SetQuietMode(math%yes)

! Test 1: the line after the tag is the section header
BLOCK
  INTEGER(I4B) :: error
  TYPE(String) :: aline

  CALL mshFile%Initiate(filename="./meshdata/two_tri3_dense.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = 0
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. 0, "GotoTag: error is zero")

  CALL mshFile%ReadLine(val=aline)
  CALL OK(TRIM(aline%chars()) .EQ. "1 2 1 2", &
          "GotoTag: next line is the header")

  CALL mshFile%DEALLOCATE()
END BLOCK

CALL e%SetStopOnError(.FALSE.)

! Test 2: a file without $Elements gives error = -2
BLOCK
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/no_elements.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()

  error = 0
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. -2, "GotoTag: missing tag gives error -2")

  CALL mshFile%DEALLOCATE()
END BLOCK

! Test 3: a file that is not open gives error = -1
BLOCK
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename="./meshdata/two_tri3_dense.msh", &
                        status="OLD", action="READ")

  error = 0
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. -1, "GotoTag: file not open gives error -1")

  CALL mshFile%DEALLOCATE()
END BLOCK

CALL e%SetStopOnError(.TRUE.)

END PROGRAM main
