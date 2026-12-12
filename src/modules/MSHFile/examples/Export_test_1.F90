!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a mesh file to an HDF5 file
!
! Export(hdf5, group) writes the mesh data under group. The test reads
! the counts and the node coordinates back from the HDF5 file. The node
! coordinates are stored entity by entity: points, curves, surfaces and
! volumes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: h5name = "Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL hdf5%Initiate(filename=h5name, mode="NEW")
CALL hdf5%OPEN()
CALL msh%Export(hdf5=hdf5, group="")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5name, mode="READ")
CALL hdf5%OPEN()

! Test 1: spatial dimension, number of nodes and of elements
BLOCK
  INTEGER(I4B) :: nsd, tNodes, tElements
  CALL hdf5%READ(dsetname="/NSD", vals=nsd)
  CALL hdf5%READ(dsetname="/tNodes", vals=tNodes)
  CALL hdf5%READ(dsetname="/tElements", vals=tElements)
  CALL OK(nsd .EQ. 2, "Export: NSD")
  CALL OK(tNodes .EQ. 5, "Export: tNodes")
  CALL OK(tElements .EQ. 5, "Export: tElements")
END BLOCK

! Test 2: number of entities of each dimension
BLOCK
  INTEGER(I4B) :: np, nc, ns, nv
  CALL hdf5%READ(dsetname="/numPointEntities", vals=np)
  CALL hdf5%READ(dsetname="/numCurveEntities", vals=nc)
  CALL hdf5%READ(dsetname="/numSurfaceEntities", vals=ns)
  CALL hdf5%READ(dsetname="/numVolumeEntities", vals=nv)
  CALL OK(np .EQ. 4, "Export: numPointEntities")
  CALL OK(nc .EQ. 4, "Export: numCurveEntities")
  CALL OK(ns .EQ. 1, "Export: numSurfaceEntities")
  CALL OK(nv .EQ. 0, "Export: numVolumeEntities")
END BLOCK

! Test 3: node coordinates, in entity order
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: expected(3, 5)
  expected = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, &
                      1.0_DFP, 0.0_DFP, 0.0_DFP, &
                      1.0_DFP, 1.0_DFP, 0.0_DFP, &
                      0.0_DFP, 1.0_DFP, 0.0_DFP, &
                      0.5_DFP, 0.5_DFP, 0.0_DFP], [3, 5])
  CALL hdf5%READ(dsetname="/nodeCoord", vals=xij)
  CALL OK(ALL(SHAPE(xij) .EQ. [3, 5]), "Export: shape of nodeCoord")
  IF (ALL(SHAPE(xij) .EQ. [3, 5])) THEN
    CALL OK(ALL(ABS(xij - expected) .LT. tol), "Export: nodeCoord")
  END IF
END BLOCK

! Test 4: local_nptrs maps a node number to its column in nodeCoord
BLOCK
  INTEGER(I4B), ALLOCATABLE :: local_nptrs(:)
  CALL hdf5%READ(dsetname="/local_nptrs", vals=local_nptrs)
  CALL OK(SIZE(local_nptrs) .EQ. 5, "Export: size of local_nptrs")
  IF (SIZE(local_nptrs) .EQ. 5) THEN
    CALL OK(ALL(local_nptrs .EQ. [1, 2, 3, 4, 5]), &
            "Export: local_nptrs")
  END IF
END BLOCK

! Test 5: physical names, two groups
BLOCK
  INTEGER(I4B) :: tpe
  INTEGER(I4B), ALLOCATABLE :: numElements(:), numNodes(:)
  CALL hdf5%READ(dsetname="/PhysicalNames/totalPhysicalEntities", &
                 vals=tpe)
  CALL hdf5%READ(dsetname="/PhysicalNames/numElements", &
                 vals=numElements)
  CALL hdf5%READ(dsetname="/PhysicalNames/numNodes", vals=numNodes)
  CALL OK(tpe .EQ. 2, "Export: totalPhysicalEntities")
  CALL OK(ALL(numElements .EQ. [1, 4]), "Export: numElements")
  CALL OK(ALL(numNodes .EQ. [2, 5]), "Export: numNodes")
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
