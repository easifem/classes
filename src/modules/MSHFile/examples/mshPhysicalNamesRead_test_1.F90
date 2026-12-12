!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the $PhysicalNames section of a gmsh file
!
! Read finds the $PhysicalNames section, then reads the dimension, the
! tag and the name of each physical group. The element and node
! counters start at zero. If the file has no such section, Read
! returns a nonzero error and leaves the object empty.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

! Test 1: read a file with six physical groups
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)

  CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .EQ. 0, "Read: error is zero")
  CALL OK(obj%isInitiated, "Read: isInitiated is true")
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 6, &
          "Read: six physical groups")
  CALL OK(ALL(obj%getNSD() .EQ. [0, 1, 1, 2, 2, 3]), "Read: NSD")
  CALL OK(ALL(obj%getPhysicalTags() .EQ. [1, 2, 3, 4, 5, 6]), &
          "Read: tags")

  names = obj%getPhysicalNames()
  CALL OK(names(1)%chars() .EQ. "corner", "Read: name 1")
  CALL OK(names(5)%chars() .EQ. "inlet face", &
          "Read: name with a blank")
  CALL OK(names(6)%chars() .EQ. "solid", "Read: name 6")

  CALL OK(ALL(obj%getNumElements() .EQ. 0), &
          "Read: element counters are zero")
  CALL OK(ALL(obj%getNumNodes() .EQ. 0), "Read: node counters are zero")
END BLOCK

! Test 2: a file without $PhysicalNames gives an error
BLOCK
  CALL mshFile%Initiate(filename="./meshdata/no_physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()

  CALL OK(error .NE. 0, "Read (no section): error is nonzero")
  CALL OK(.NOT. obj%isInitiated, "Read (no section): not initiated")
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 0, &
          "Read (no section): no physical groups")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
