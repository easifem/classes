!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write a new mshFormat_ object and read it back
!
! A new object describes an ASCII file of version 4.1 with data size 8.
! The getters agree with the format line "4.1 0 8". Reading the written
! section gives an object with the same values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Write_mshFormat_test_2_out.msh"
TYPE(mshFormat_) :: obj, obj2
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

! Test 1: the defaults of a new object
CALL CheckFormat(obj, "New object: ")

CALL afile%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL obj%WRITE(afile=afile)
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=filename, status="OLD", action="READ")
CALL afile%OPEN()
error = 0
CALL obj2%READ(mshFile=afile, error=error)
CALL afile%DEALLOCATE(delete=math%yes)

! Test 2: the object read back has the same values
CALL OK(error .EQ. 0, "Read back: error is zero")
CALL CheckFormat(obj2, "Read back: ")

! Test 3: Deallocate gives the defaults again
CALL obj2%DEALLOCATE()
CALL CheckFormat(obj2, "Deallocate: ")

CONTAINS

! Checks that all getters describe the format "4.1 0 8"
SUBROUTINE CheckFormat(fmt, label)
  TYPE(mshFormat_), INTENT(IN) :: fmt
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ABS(fmt%GetVersion() - 4.1_DFP) .LT. 1.0E-10_DFP, &
          label//"version is 4.1")
  CALL OK(fmt%GetMajorVersion() .EQ. 4, label//"major version is 4")
  CALL OK(fmt%GetMinorVersion() .EQ. 1, label//"minor version is 1")
  CALL OK(fmt%GetFileType() .EQ. 0, label//"file type is 0")
  CALL OK(fmt%GetDataSize() .EQ. 8, label//"data size is 8")
  CALL OK(TRIM(fmt%GetMeshFormat()) .EQ. "4.1 0 8", &
          label//"mesh format is '4.1 0 8'")
END SUBROUTINE CheckFormat

END PROGRAM main
