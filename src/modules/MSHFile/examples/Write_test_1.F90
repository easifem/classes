!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the $PhysicalNames section to a file
!
! Write prints the $PhysicalNames section in gmsh format: the number of
! groups, then one line `dim tag "name"` per group. The test reads a
! file, writes its groups to a new file, and reads that file back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outname = "./Write_test_1_out.msh"
TYPE(mshPhysicalNames_) :: obj, obj2
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename="./meshdata/physical_names.msh", &
                    status="OLD", action="READ")
CALL afile%OPEN()
CALL obj%READ(mshFile=afile, error=error)
CALL afile%DEALLOCATE()

! Test 1: write, then read the written file back
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)

  CALL afile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
  CALL afile%OPEN()
  CALL obj%WRITE(afile=afile)
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=outname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL obj2%READ(mshFile=afile, error=error)
  CALL afile%DEALLOCATE(delete=math%yes)

  CALL OK(error .EQ. 0, "Write: written file can be read")
  CALL OK(ALL(obj2%getNSD() .EQ. obj%getNSD()), "Write: NSD")
  CALL OK(ALL(obj2%getPhysicalTags() .EQ. obj%getPhysicalTags()), &
          "Write: tags")
  names = obj2%getPhysicalNames()
  CALL OK(names(5)%chars() .EQ. "inlet face", "Write: names")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()

END PROGRAM main
