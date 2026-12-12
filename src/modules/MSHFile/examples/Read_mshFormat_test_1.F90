!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the $MeshFormat section of a msh 4.1 file
!
! Read finds the $MeshFormat tag and reads the line after it:
! version, file type and data size. The file has a $Comments section
! before $MeshFormat, so Read must skip it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./meshdata/mshFormat_v41.msh"
TYPE(mshFormat_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=fname, status="OLD", action="READ")
CALL mshFile%OPEN()

error = 0
CALL obj%READ(mshFile=mshFile, error=error)

! Test 1: error flag is zero
CALL OK(error .EQ. 0, "Read (v4.1): error is zero")

! Test 2: version
CALL OK(ABS(obj%GetVersion() - 4.1_DFP) .LT. 1.0E-10_DFP, &
        "Read (v4.1): version is 4.1")

! Test 3: major and minor version
CALL OK(obj%GetMajorVersion() .EQ. 4, "Read (v4.1): major version is 4")
CALL OK(obj%GetMinorVersion() .EQ. 1, "Read (v4.1): minor version is 1")

! Test 4: file type and data size
CALL OK(obj%GetFileType() .EQ. 0, "Read (v4.1): file type is 0 (ASCII)")
CALL OK(obj%GetDataSize() .EQ. 8, "Read (v4.1): data size is 8")

! Test 5: mesh format string
CALL OK(TRIM(obj%GetMeshFormat()) .EQ. "4.1 0 8", &
        "Read (v4.1): mesh format is '4.1 0 8'")

CALL mshFile%DEALLOCATE()
CALL obj%DEALLOCATE()

END PROGRAM main
