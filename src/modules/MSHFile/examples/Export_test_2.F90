!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a mesh file to a text file in the Gmsh format
!
! Export(afile) writes the mesh format, the physical names, the
! entities, the nodes and the elements to an open text file. The test
! writes the mesh to a new file and reads that file again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: outname = "Export_test_2.msh"
TYPE(MSHFile_) :: msh, msh2
TYPE(TxtFile_) :: afile

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL msh%Export(afile=afile)
CALL afile%CLOSE()
CALL afile%DEALLOCATE()

CALL msh2%Initiate(filename=outname, status="OLD", action="READ")
CALL msh2%OPEN()

! Test 1: the exported file can be read again
BLOCK
  INTEGER(I4B) :: ierr
  ierr = -1
  CALL msh2%READ(error=ierr)
  CALL OK(ierr .EQ. 0, "Export: read the exported file")
END BLOCK

! Test 2: point entities keep their nodes
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 1, 4
    nptrs = msh2%GetIntNodeNumber(dim=0, tag=ii)
    isok = isok .AND. SIZE(nptrs) .EQ. 1
    IF (isok) isok = nptrs(1) .EQ. ii
  END DO
  CALL OK(isok, "Export: nodes of point entities")
END BLOCK

! Test 3: the surface entity keeps its node
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  nptrs = msh2%GetIntNodeNumber(dim=2, tag=1)
  CALL OK(SIZE(nptrs) .EQ. 1, "Export: size, surface 1")
  IF (SIZE(nptrs) .EQ. 1) THEN
    CALL OK(nptrs(1) .EQ. 5, "Export: node of surface 1")
  END IF
END BLOCK

CALL msh2%DEALLOCATE()
CALL msh%DEALLOCATE()

! delete the file written by the test
BLOCK
  INTEGER :: unitno
  OPEN (NEWUNIT=unitno, FILE=outname, STATUS="OLD", &
        ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END BLOCK
END PROGRAM main
