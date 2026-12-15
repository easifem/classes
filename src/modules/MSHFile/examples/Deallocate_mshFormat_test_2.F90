!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Deallocate resets an object of a type that extends mshFormat_
!
! After Read of a msh 2.2 file, Deallocate resets the components of the
! parent type mshFormat_. The components of the extended type are kept.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshFormat_Class, ONLY: TypemshFormat
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE, EXTENDS(mshFormat_) :: MyFormat_
  INTEGER(I4B) :: myTag = 0
END TYPE MyFormat_

CHARACTER(*), PARAMETER :: fname = "./meshdata/mshFormat_v22.msh"
TYPE(MyFormat_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=fname, status="OLD", action="READ")
CALL mshFile%OPEN()
error = 0
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()
obj%myTag = 5

! Test 1: the object holds the values of the file before Deallocate
CALL OK(error .EQ. 0, "Read: no error")
CALL OK(obj%GetMajorVersion() .EQ. 2, "Read: major version is 2")

CALL obj%DEALLOCATE()

! Test 2: version numbers are reset
CALL OK(obj%GetVersion() .EQ. TypemshFormat%GetVersion(), &
        "Deallocate: version reset")
CALL OK(obj%GetMajorVersion() .EQ. TypemshFormat%GetMajorVersion(), &
        "Deallocate: major version reset")
CALL OK(obj%GetMinorVersion() .EQ. TypemshFormat%GetMinorVersion(), &
        "Deallocate: minor version reset")

! Test 3: file type, data size and format string are reset
CALL OK(obj%GetFileType() .EQ. TypemshFormat%GetFileType(), &
        "Deallocate: file type reset")
CALL OK(obj%GetDataSize() .EQ. TypemshFormat%GetDataSize(), &
        "Deallocate: data size reset")
CALL OK(obj%GetMeshFormat() .EQ. TypemshFormat%GetMeshFormat(), &
        "Deallocate: mesh format reset")

! Test 4: the component of the extended type is kept
CALL OK(obj%myTag .EQ. 5, "Deallocate: extended component kept")

END PROGRAM main
