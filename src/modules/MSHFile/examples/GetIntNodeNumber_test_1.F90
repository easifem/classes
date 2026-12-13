!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the interior node numbers of an entity
!
! GetIntNodeNumber(dim, tag) returns the node numbers that the mesh file
! lists in the node block of the entity. The argument tag is the
! position of the entity in its list (Gmsh numbers entities 1, 2, ...).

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
CALL msh%READ()

! Test 1: point entity 3 holds node 3
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh%GetIntNodeNumber(dim=0, tag=3)
  CALL OK(SIZE(nptrs) .EQ. 1, "GetIntNodeNumber: size, point 3")
  IF (SIZE(nptrs) .EQ. 1) THEN
    CALL OK(nptrs(1) .EQ. 3, "GetIntNodeNumber: value, point 3")
  END IF
END BLOCK

! Test 2: every curve entity returns an empty array
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 1, 4
    nptrs = msh%GetIntNodeNumber(dim=1, tag=ii)
    isok = isok .AND. SIZE(nptrs) .EQ. 0
  END DO
  CALL OK(isok, "GetIntNodeNumber: curves have no interior node")
END BLOCK

! Test 3: surface entity 1 holds node 5
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh%GetIntNodeNumber(dim=2, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 1, "GetIntNodeNumber: size, surface 1")
  IF (SIZE(nptrs) .EQ. 1) THEN
    CALL OK(nptrs(1) .EQ. 5, "GetIntNodeNumber: value, surface 1")
  END IF
END BLOCK

CALL msh%DEALLOCATE()
END PROGRAM main
