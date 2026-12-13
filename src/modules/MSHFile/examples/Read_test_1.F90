!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a Gmsh 4.1 ASCII mesh file
!
! The mesh is the unit square with four 3-node triangles. It has four
! point entities, four curve entities and one surface entity. The
! interior node 5 belongs to surface 1; the curves have no interior
! nodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
TYPE(MSHFile_) :: msh

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()

! Test 1: Read returns error = 0
BLOCK
  INTEGER(I4B) :: ierr
  ierr = -1
  CALL msh%READ(error=ierr)
  CALL OK(ierr .EQ. 0, "Read: error is zero")
END BLOCK

! Test 2: each point entity holds its own node
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 1, 4
    nptrs = msh%GetIntNodeNumber(dim=0, tag=ii)
    isok = isok .AND. SIZE(nptrs) .EQ. 1
    IF (isok) isok = nptrs(1) .EQ. ii
  END DO
  CALL OK(isok, "Read: node of each point entity")
END BLOCK

! Test 3: curve entities have no interior nodes
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh%GetIntNodeNumber(dim=1, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 0, "Read: curve 1 has no interior node")
END BLOCK

! Test 4: the surface entity holds the interior node 5
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh%GetIntNodeNumber(dim=2, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 1, "Read: surface 1 has one node")
  IF (SIZE(nptrs) .EQ. 1) THEN
    CALL OK(nptrs(1) .EQ. 5, "Read: surface 1 holds node 5")
  END IF
END BLOCK

CALL msh%DEALLOCATE()
END PROGRAM main
