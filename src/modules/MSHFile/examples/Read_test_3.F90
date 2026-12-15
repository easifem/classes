!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a mesh file that has no $PhysicalNames section
!
! The mesh has four 4-node tetrahedra. Point 1 and volume 1 have physical
! tags, but no group has a name, so the file has no $PhysicalNames
! section. Read ignores these tags and reads the rest of the mesh.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/unnamed_groups_tet4.msh"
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

! Test 2: point 1 holds node 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  LOGICAL :: isok
  nptrs = msh%GetIntNodeNumber(dim=0, tag=1)
  isok = SIZE(nptrs) .EQ. 1
  IF (isok) isok = nptrs(1) .EQ. 1
  CALL OK(isok, "Read: node of point 1")
END BLOCK

! Test 3: volume 1 holds the interior node 5
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  LOGICAL :: isok
  nptrs = msh%GetIntNodeNumber(dim=3, tag=1)
  isok = SIZE(nptrs) .EQ. 1
  IF (isok) isok = nptrs(1) .EQ. 5
  CALL OK(isok, "Read: node of volume 1")
END BLOCK

CALL msh%DEALLOCATE()
END PROGRAM main
