!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the data of all physical groups from an empty object
!
! An object holds no data before Read, after Deallocate, and after Read
! of a file without physical names. Then getPhysicalNames,
! getPhysicalTags, getNSD, getNumElements and getNumNodes return an
! empty array.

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

! Test 1: a new object
CALL CheckEmpty("new object")

! Test 2: an object after Deallocate
BLOCK
  CALL ReadFile("./meshdata/physical_names.msh")
  CALL OK(SIZE(obj%getPhysicalTags()) .EQ. 6, "six groups after Read")
  CALL obj%DEALLOCATE()
  CALL CheckEmpty("after Deallocate")
END BLOCK

! Test 3: Read of a file without physical names empties the object
BLOCK
  CALL ReadFile("./meshdata/physical_names.msh")
  CALL ReadFile("./meshdata/no_physical_names.msh")
  CALL CheckEmpty("file without names")
END BLOCK

CONTAINS

SUBROUTINE ReadFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
    !! mesh file to read into obj

  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()
END SUBROUTINE ReadFile

SUBROUTINE CheckEmpty(label)
  CHARACTER(*), INTENT(IN) :: label
    !! text added to the name of each check
  TYPE(String), ALLOCATABLE :: names(:)
  INTEGER(I4B), ALLOCATABLE :: vals(:)

  names = obj%getPhysicalNames()
  CALL OK(SIZE(names) .EQ. 0, "getPhysicalNames: "//label)

  vals = obj%getPhysicalTags()
  CALL OK(SIZE(vals) .EQ. 0, "getPhysicalTags: "//label)

  vals = obj%getNSD()
  CALL OK(SIZE(vals) .EQ. 0, "getNSD: "//label)

  vals = obj%getNumElements()
  CALL OK(SIZE(vals) .EQ. 0, "getNumElements: "//label)

  vals = obj%getNumNodes()
  CALL OK(SIZE(vals) .EQ. 0, "getNumNodes: "//label)
END SUBROUTINE CheckEmpty

END PROGRAM main
