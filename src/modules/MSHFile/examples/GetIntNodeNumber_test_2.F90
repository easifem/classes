!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the interior node numbers when entity tags have gaps
!
! The argument tag of GetIntNodeNumber is the Gmsh tag of the entity, not
! its position in the file. The mesh has the points 2, 3, 4 and 6, the
! curve 9 and the surfaces 5 and 7.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/sparse_entity_tags.msh"
TYPE(MSHFile_) :: msh

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

! Test 1: points 2, 3, 4 and 6 hold the nodes 1, 2, 3 and 4
BLOCK
  INTEGER(I4B), PARAMETER :: tags(4) = [2, 3, 4, 6]
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 1, 4
    nptrs = msh%GetIntNodeNumber(dim=0, tag=tags(ii))
    isok = isok .AND. SIZE(nptrs) .EQ. 1
    IF (isok) isok = nptrs(1) .EQ. ii
  END DO
  CALL OK(isok, "GetIntNodeNumber: nodes of points")
END BLOCK

! Test 2: curve 9 has no interior node
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh%GetIntNodeNumber(dim=1, tag=9)
  CALL OK(SIZE(nptrs) .EQ. 0, "GetIntNodeNumber: curve 9 is empty")
END BLOCK

! Test 3: surfaces 5 and 7 hold the nodes 5 and 6
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  LOGICAL :: isok
  nptrs = msh%GetIntNodeNumber(dim=2, tag=5)
  isok = SIZE(nptrs) .EQ. 1
  IF (isok) isok = nptrs(1) .EQ. 5
  CALL OK(isok, "GetIntNodeNumber: node of surface 5")
  nptrs = msh%GetIntNodeNumber(dim=2, tag=7)
  isok = SIZE(nptrs) .EQ. 1
  IF (isok) isok = nptrs(1) .EQ. 6
  CALL OK(isok, "GetIntNodeNumber: node of surface 7")
END BLOCK

CALL msh%DEALLOCATE()
END PROGRAM main
