!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetVersion, GetMajorVersion, GetMinorVersion of mshFormat_
!
! After Read of a msh 2.2 file, GetVersion returns 2.2,
! GetMajorVersion returns 2 and GetMinorVersion returns 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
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

! Test 1: GetVersion
BLOCK
  REAL(DFP) :: version
  version = obj%GetVersion()
  CALL OK(ABS(version - 2.2_DFP) .LT. 1.0E-10_DFP, &
          "GetVersion: version is 2.2")
END BLOCK

! Test 2: GetMajorVersion
CALL OK(obj%GetMajorVersion() .EQ. 2, "GetMajorVersion: 2")

! Test 3: GetMinorVersion
CALL OK(obj%GetMinorVersion() .EQ. 2, "GetMinorVersion: 2")

CALL obj%DEALLOCATE()

END PROGRAM main
