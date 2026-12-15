!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a mesh file that has physical groups without a name
!
! Gmsh writes only the named physical groups to $PhysicalNames. In this
! mesh, curve 2 is in the group "right" and surface 1 is in the group
! "domain". Point 1, curve 1 and surface 1 also have tags without a
! name. Read skips these tags and counts only the named groups.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/unnamed_groups.msh"
CHARACTER(*), PARAMETER :: h5name = "Read_test_2.h5"
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: hdf5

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

! Export the mesh to check the data of the physical groups
CALL hdf5%Initiate(filename=h5name, mode="NEW")
CALL hdf5%OPEN()
CALL msh%Export(hdf5=hdf5, group="")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5name, mode="READ")
CALL hdf5%OPEN()

! Test 2: only the named groups are stored, with the right counts
BLOCK
  INTEGER(I4B) :: tpe
  INTEGER(I4B), ALLOCATABLE :: numElements(:), numNodes(:)
  CALL hdf5%READ(dsetname="/PhysicalNames/totalPhysicalEntities", &
                 vals=tpe)
  CALL hdf5%READ(dsetname="/PhysicalNames/numElements", &
                 vals=numElements)
  CALL hdf5%READ(dsetname="/PhysicalNames/numNodes", vals=numNodes)
  CALL OK(tpe .EQ. 2, "Read: two named groups")
  CALL OK(ALL(numElements .EQ. [1, 4]), "Read: elements in groups")
  CALL OK(ALL(numNodes .EQ. [2, 5]), "Read: nodes in groups")
END BLOCK

! Test 3: the named groups hold their own entities
BLOCK
  INTEGER(I4B), ALLOCATABLE :: right(:), domain(:)
  LOGICAL :: isok
  CALL hdf5%READ(dsetname="/PhysicalNames/entities_1", vals=right)
  CALL hdf5%READ(dsetname="/PhysicalNames/entities_2", vals=domain)
  isok = SIZE(right) .EQ. 1
  IF (isok) isok = right(1) .EQ. 2
  CALL OK(isok, "Read: entities of the group right")
  isok = SIZE(domain) .EQ. 1
  IF (isok) isok = domain(1) .EQ. 1
  CALL OK(isok, "Read: entities of the group domain")
END BLOCK

! Test 4: the entity keeps the tag without a name
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  LOGICAL :: isok
  CALL hdf5%READ(dsetname="/surfaceEntities_1/physicalTag", vals=tags)
  isok = SIZE(tags) .EQ. 2
  IF (isok) isok = ALL(tags .EQ. [3, 2])
  CALL OK(isok, "Read: physical tags of surface 1")
END BLOCK

CALL hdf5%DEALLOCATE()
CALL msh%DEALLOCATE()

! delete the file written by the test
BLOCK
  INTEGER :: unitno
  OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACCESS="STREAM", &
        FORM="UNFORMATTED", ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END BLOCK
END PROGRAM main
