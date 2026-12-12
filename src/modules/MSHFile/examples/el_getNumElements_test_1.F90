!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the header values of the $Elements section
!
! GetNumEntityBlocks, GetNumElements, GetMinElementTag and
! GetMaxElementTag return the values that Read stored. A new
! object returns zero for all of them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/two_tri3_sparse.msh"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: mshFile

CALL e%SetQuietMode(math%yes)

! Test 1: a new object returns zero
BLOCK
  CALL OK(obj%GetNumEntityBlocks() .EQ. 0, &
          "GetNumEntityBlocks: zero for a new object")
  CALL OK(obj%GetNumElements() .EQ. 0, &
          "GetNumElements: zero for a new object")
  CALL OK(obj%GetMinElementTag() .EQ. 0, &
          "GetMinElementTag: zero for a new object")
  CALL OK(obj%GetMaxElementTag() .EQ. 0, &
          "GetMaxElementTag: zero for a new object")
END BLOCK

! Test 2: values after Read of header "1 2 5 9"
BLOCK
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()
  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(obj%GetNumEntityBlocks() .EQ. 1, "GetNumEntityBlocks: 1")
  CALL OK(obj%GetNumElements() .EQ. 2, "GetNumElements: 2")
  CALL OK(obj%GetMinElementTag() .EQ. 5, "GetMinElementTag: 5")
  CALL OK(obj%GetMaxElementTag() .EQ. 9, "GetMaxElementTag: 9")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
