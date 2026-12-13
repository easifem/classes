!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the node coordinates of an entity
!
! SetNodeCoord(dim, tag, NodeCoord) replaces the coordinates of the
! interior nodes of an entity. NodeCoord has shape (3, number of interior
! nodes). The test moves the interior node of surface 1 and reads the
! new coordinates from the HDF5 file that Export writes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: h5name = "SetNodeCoord_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

! move node 5 (surface 1) and node 2 (point 2)
CALL msh%SetNodeCoord(dim=2, tag=1, &
                      NodeCoord=RESHAPE([0.25_DFP, 0.75_DFP, 0.0_DFP], &
                                        [3, 1]))
CALL msh%SetNodeCoord(dim=0, tag=2, &
                      NodeCoord=RESHAPE([2.0_DFP, 0.0_DFP, 0.0_DFP], &
                                        [3, 1]))

CALL hdf5%Initiate(filename=h5name, mode="NEW")
CALL hdf5%OPEN()
CALL msh%Export(hdf5=hdf5, group="")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5name, mode="READ")
CALL hdf5%OPEN()

! Test 1: the coordinates of the surface node changed
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CALL hdf5%READ(dsetname="/nodeCoord", vals=xij)
  CALL OK(ALL(ABS(xij(:, 5) - [0.25_DFP, 0.75_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: surface 1")
END BLOCK

! Test 2: the coordinates of the point node changed
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CALL hdf5%READ(dsetname="/nodeCoord", vals=xij)
  CALL OK(ALL(ABS(xij(:, 2) - [2.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: point 2")
END BLOCK

! Test 3: the other nodes keep their coordinates
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CALL hdf5%READ(dsetname="/nodeCoord", vals=xij)
  CALL OK(ALL(ABS(xij(:, 3) - [1.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: point 3 unchanged")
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
