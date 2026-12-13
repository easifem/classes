!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the header of the $Elements section of a msh4 file
!
! Read finds the `$Elements` tag and reads the header line
! `numEntityBlocks numElements minElementTag maxElementTag`.
! The mesh has one entity block with two triangles, tags 1 and 2.
! A second Read on the same open file gives the same values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/two_tri3_dense.msh"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: mshFile

CALL e%SetQuietMode(math%yes)

! The default mshFormat_ is version 4.1
CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshFile%OPEN()

! Test 1: Read the header of $Elements
BLOCK
  INTEGER(I4B) :: error

  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)

  CALL OK(error .EQ. 0, "Read: error is zero")
  CALL OK(obj%GetNumEntityBlocks() .EQ. 1, "Read: numEntityBlocks")
  CALL OK(obj%GetNumElements() .EQ. 2, "Read: numElements")
  CALL OK(obj%GetMinElementTag() .EQ. 1, "Read: minElementTag")
  CALL OK(obj%GetMaxElementTag() .EQ. 2, "Read: maxElementTag")
END BLOCK

! Test 2: a second Read on the same open file gives the same values
BLOCK
  INTEGER(I4B) :: error

  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)

  CALL OK(error .EQ. 0, "Read again: error is zero")
  CALL OK(obj%GetNumEntityBlocks() .EQ. 1, "Read again: numEntityBlocks")
  CALL OK(obj%GetNumElements() .EQ. 2, "Read again: numElements")
  CALL OK(obj%GetMinElementTag() .EQ. 1, "Read again: minElementTag")
  CALL OK(obj%GetMaxElementTag() .EQ. 2, "Read again: maxElementTag")
END BLOCK

CALL obj%DEALLOCATE()
CALL mshFile%DEALLOCATE()

END PROGRAM main
