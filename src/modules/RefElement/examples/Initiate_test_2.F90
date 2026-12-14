!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate and the Get methods of Topology class

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle3
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

TYPE(Topology_) :: obj

! Test 1: a new object is empty
BLOCK
  CALL OK(obj%GetNNE() .EQ. 0, "empty: nne is 0")
  CALL OK(SIZE(obj%GetNptrs()) .EQ. 0, "empty: nptrs has size 0")
  CALL OK(obj%GetName() .EQ. 0, "empty: name is 0")
  CALL OK(obj%GetXiDimension() .EQ. 0, "empty: xidimension is 0")
END BLOCK

! Test 2: Initiate stores nptrs, name and xidimension
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)

  CALL obj%Initiate(nptrs=[4, 7, 9], name=Triangle3, xiDimension=2)
  nptrs = obj%GetNptrs()

  CALL OK(ALL(nptrs .EQ. [4, 7, 9]), "nptrs is [4, 7, 9]")
  CALL OK(obj%GetNNE() .EQ. 3, "nne is 3")
  CALL OK(obj%GetName() .EQ. Triangle3, "name is Triangle3")
  CALL OK(obj%GetXiDimension() .EQ. 2, "xidimension is 2")
END BLOCK

! Test 3: Initiate again replaces the old content
BLOCK
  CALL obj%Initiate(nptrs=[1, 2], name=Triangle3, xiDimension=1)
  CALL OK(obj%GetNNE() .EQ. 2, "again: nne is 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
