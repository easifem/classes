!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets mshFormat_ to its default state
!
! After Read of a msh 2.2 file, Deallocate resets every component
! to the value of the default object TypemshFormat.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshFormat_Class, ONLY: TypemshFormat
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

CALL obj%DEALLOCATE()

! Test 1: version numbers are reset
CALL OK(obj%GetVersion() .EQ. TypemshFormat%GetVersion(), &
        "Deallocate: version reset")
CALL OK(obj%GetMajorVersion() .EQ. TypemshFormat%GetMajorVersion(), &
        "Deallocate: major version reset")
CALL OK(obj%GetMinorVersion() .EQ. TypemshFormat%GetMinorVersion(), &
        "Deallocate: minor version reset")

! Test 2: file type, data size and format string are reset
CALL OK(obj%GetFileType() .EQ. TypemshFormat%GetFileType(), &
        "Deallocate: file type reset")
CALL OK(obj%GetDataSize() .EQ. TypemshFormat%GetDataSize(), &
        "Deallocate: data size reset")
CALL OK(obj%GetMeshFormat() .EQ. TypemshFormat%GetMeshFormat(), &
        "Deallocate: mesh format reset")

END PROGRAM main
