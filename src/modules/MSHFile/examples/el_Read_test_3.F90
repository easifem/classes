!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a msh 2.2 file into an object that holds msh 4.1 values
!
! The $Elements header of a msh 2.2 file has only the number of
! elements. Read resets the object first, so the number of entity blocks
! and the tag bounds of the previous file do not remain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file4 = "./meshdata/two_tri3_sparse.msh"
CHARACTER(*), PARAMETER :: file2 = "./meshdata/mshElements_v2.msh"
TYPE(mshElements_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: msh 4.1 file with the header "1 2 5 9"
BLOCK
  TYPE(mshFormat_) :: fmt
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  error = 0
  CALL mshFile%Initiate(filename=file4, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL fmt%READ(mshFile=mshFile, error=error)
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read (msh 4.1): error is zero")
  CALL OK(obj%GetNumEntityBlocks() .EQ. 1, &
          "Read (msh 4.1): numEntityBlocks")
  CALL OK(obj%GetMaxElementTag() .EQ. 9, "Read (msh 4.1): maxElementTag")
END BLOCK

! Test 2: msh 2.2 file with 3 elements, read into the same object
BLOCK
  TYPE(mshFormat_) :: fmt
  TYPE(TxtFile_) :: mshFile
  INTEGER(I4B) :: error

  error = 0
  CALL mshFile%Initiate(filename=file2, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL fmt%READ(mshFile=mshFile, error=error)
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read (msh 2.2): error is zero")
  CALL OK(obj%GetNumElements() .EQ. 3, "Read (msh 2.2): numElements")
  CALL OK(obj%GetNumEntityBlocks() .EQ. 0, &
          "Read (msh 2.2): numEntityBlocks is reset")
  CALL OK(obj%GetMinElementTag() .EQ. 0, &
          "Read (msh 2.2): minElementTag is reset")
  CALL OK(obj%GetMaxElementTag() .EQ. 0, &
          "Read (msh 2.2): maxElementTag is reset")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
