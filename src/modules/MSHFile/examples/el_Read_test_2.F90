!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the $Elements header of a mesh with sparse element tags
!
! The mesh has two elements with tags 5 and 9. Read returns the
! number of elements and the smallest and largest tag as written
! in the file header.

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

CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshFile%OPEN()

! Test 1: header with sparse element tags
BLOCK
  INTEGER(I4B) :: error

  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)

  CALL OK(error .EQ. 0, "Read (sparse): error is zero")
  CALL OK(obj%GetNumEntityBlocks() .EQ. 1, "Read (sparse): numEntityBlocks")
  CALL OK(obj%GetNumElements() .EQ. 2, "Read (sparse): numElements")
  CALL OK(obj%GetMinElementTag() .EQ. 5, "Read (sparse): minElementTag")
  CALL OK(obj%GetMaxElementTag() .EQ. 9, "Read (sparse): maxElementTag")
END BLOCK

CALL obj%DEALLOCATE()
CALL mshFile%DEALLOCATE()

END PROGRAM main
