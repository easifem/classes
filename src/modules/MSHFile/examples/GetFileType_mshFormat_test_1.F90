!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetFileType, GetDataSize, GetMeshFormat of mshFormat_
!
! After Read of the line "2.2 0 8", GetFileType returns 0 (ASCII),
! GetDataSize returns 8 and GetMeshFormat returns "2.2 0 8".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./meshdata/mshFormat_v22.msh"
TYPE(mshFormat_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=fname, status="OLD", action="READ")
CALL mshFile%OPEN()
error = 0
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: GetFileType
CALL OK(obj%GetFileType() .EQ. 0, "GetFileType: 0 (ASCII)")

! Test 2: GetDataSize
CALL OK(obj%GetDataSize() .EQ. 8, "GetDataSize: 8")

! Test 3: GetMeshFormat
BLOCK
  CHARACTER(10) :: meshFormat
  meshFormat = obj%GetMeshFormat()
  CALL OK(TRIM(meshFormat) .EQ. "2.2 0 8", "GetMeshFormat: '2.2 0 8'")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
