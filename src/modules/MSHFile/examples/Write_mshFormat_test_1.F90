!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the $MeshFormat section to a text file
!
! Write writes three lines: $MeshFormat, the format line and
! $EndMeshFormat. The test writes the section, reads the lines back,
! and then reads the written file with Read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: infile = "./meshdata/mshFormat_v22.msh"
CHARACTER(*), PARAMETER :: outfile = "./Write_mshFormat_test_1_out.msh"
TYPE(mshFormat_) :: obj
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

! Read a msh 2.2 format section
CALL OpenToRead(afile, infile)
error = 0
CALL obj%READ(mshFile=afile, error=error)
CALL afile%DEALLOCATE()

! Write it to a new file
CALL afile%Initiate(filename=outfile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL obj%WRITE(afile=afile)
CALL afile%DEALLOCATE()

! Test 1: the file has the three lines of the section
BLOCK
  CHARACTER(32) :: aline(3)
  INTEGER(I4B) :: ii

  CALL OpenToRead(afile, outfile)
  DO ii = 1, 3
    CALL afile%READ(val=aline(ii))
  END DO
  CALL afile%DEALLOCATE()

  CALL OK(TRIM(aline(1)) .EQ. "$MeshFormat", "Write: line 1")
  CALL OK(TRIM(aline(2)) .EQ. "2.2 0 8", "Write: line 2")
  CALL OK(TRIM(aline(3)) .EQ. "$EndMeshFormat", "Write: line 3")
END BLOCK

! Test 2: Read of the written file gives the same format
BLOCK
  TYPE(mshFormat_) :: obj2

  CALL OpenToRead(afile, outfile)
  error = 0
  CALL obj2%READ(mshFile=afile, error=error)
  CALL afile%DEALLOCATE(delete=math%yes)

  CALL OK(error .EQ. 0, "Write: written file can be read")
  CALL OK(obj2%GetMeshFormat() .EQ. obj%GetMeshFormat(), &
          "Write: same mesh format after reading back")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE OpenToRead(bfile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CHARACTER(*), INTENT(IN) :: filename
  CALL bfile%Initiate(filename=filename, status="OLD", action="READ")
  CALL bfile%OPEN()
END SUBROUTINE OpenToRead

END PROGRAM main
