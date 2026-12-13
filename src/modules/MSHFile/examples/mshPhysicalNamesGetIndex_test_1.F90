!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find the index of a physical group by name, or by dim and tag
!
! getIndex returns the position of a group in the arrays of the object.
! It finds a group by its name, by its dimension and tag, or lists all
! groups of one dimension. It returns 0 for a group that does not
! exist. The mesh has six groups: (0, 1, corner), (1, 2, bottom),
! (1, 3, top), (2, 4, domain), (2, 5, inlet face), (3, 6, solid).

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

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: index from one name
BLOCK
  CALL OK(obj%getIndex(name=String("top")) .EQ. 3, &
          "getIndex(name): top")
  CALL OK(obj%getIndex(name=String("inlet face")) .EQ. 5, &
          "getIndex(name): name with a space")
  CALL OK(obj%getIndex(name=String("none")) .EQ. 0, &
          "getIndex(name): unknown name")
END BLOCK

! Test 2: indices from several names
BLOCK
  INTEGER(I4B) :: indx(3)
  indx = obj%getIndex(name=[String("solid"), String("none"), &
                            String("corner")])
  CALL OK(ALL(indx .EQ. [6, 0, 1]), "getIndex(names)")
END BLOCK

! Test 3: index from dim and tag
BLOCK
  CALL OK(obj%getIndex(dim=2, tag=4) .EQ. 4, "getIndex(dim, tag)")
  CALL OK(obj%getIndex(dim=1, tag=4) .EQ. 0, &
          "getIndex(dim, tag): wrong dim")
END BLOCK

! Test 4: indices of all groups of one dim
BLOCK
  INTEGER(I4B), ALLOCATABLE :: indx(:)
  indx = obj%getIndex(dim=1)
  CALL OK(SIZE(indx) .EQ. 2, "getIndex(dim): size")
  CALL OK(ALL(indx .EQ. [2, 3]), "getIndex(dim): values")
  indx = obj%getIndex(dim=4)
  CALL OK(SIZE(indx) .EQ. 0, "getIndex(dim=4): empty")
END BLOCK

! Test 5: indices from dim and several tags
BLOCK
  INTEGER(I4B) :: indx(3)
  indx = obj%getIndex(dim=2, tag=[5, 4, 6])
  CALL OK(ALL(indx .EQ. [5, 4, 0]), "getIndex(dim, tags)")
END BLOCK

! Test 6: an empty object gives 0 for a name
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%getIndex(name=String("top")) .EQ. 0, &
          "getIndex(name): empty object")
END BLOCK

END PROGRAM main
