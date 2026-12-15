!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write an mshFormat_ object that cannot change
!
! Write does not change the object. It accepts an INTENT(IN) argument,
! so the constant TypemshFormat can be written too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshFormat_Class, ONLY: TypemshFormat
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Write_mshFormat_test_3_out.msh"
TYPE(TxtFile_) :: afile
CHARACTER(32) :: aline(3)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename=filename, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL WriteFormat(TypemshFormat, afile)
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=filename, status="OLD", action="READ")
CALL afile%OPEN()
DO ii = 1, 3
  CALL afile%READ(val=aline(ii))
END DO
CALL afile%DEALLOCATE(delete=math%yes)

! Test 1: the file has the three lines of the section
CALL OK(TRIM(aline(1)) .EQ. "$MeshFormat", "Write: line 1")
CALL OK(TRIM(aline(2)) .EQ. "4.1 0 8", "Write: line 2")
CALL OK(TRIM(aline(3)) .EQ. "$EndMeshFormat", "Write: line 3")

CONTAINS

! Writes an object that this routine cannot change
SUBROUTINE WriteFormat(obj, bfile)
  TYPE(mshFormat_), INTENT(IN) :: obj
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CALL obj%WRITE(afile=bfile)
END SUBROUTINE WriteFormat

END PROGRAM main
