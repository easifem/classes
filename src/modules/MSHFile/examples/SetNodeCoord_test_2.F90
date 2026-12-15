!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Set the node coordinates when entity tags have gaps
!
! The argument tag of SetNodeCoord is the Gmsh tag of the entity, not its
! position in the file. The test moves the node of point 2, which is the
! first point, and the node of surface 7, which is the second surface.
! It reads the coordinates from the HDF5 file that Export writes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/sparse_entity_tags.msh"
CHARACTER(*), PARAMETER :: h5name = "SetNodeCoord_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: hdf5
REAL(DFP), ALLOCATABLE :: xij(:, :)

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL msh%SetNodeCoord(dim=0, tag=2, &
                      NodeCoord=RESHAPE([-1.0_DFP, 0.0_DFP, 0.0_DFP], &
                                        [3, 1]))
CALL msh%SetNodeCoord(dim=2, tag=7, &
                      NodeCoord=RESHAPE([0.2_DFP, 0.6_DFP, 0.0_DFP], &
                                        [3, 1]))

CALL hdf5%Initiate(filename=h5name, mode="NEW")
CALL hdf5%OPEN()
CALL msh%Export(hdf5=hdf5, group="")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=h5name, mode="READ")
CALL hdf5%OPEN()
CALL hdf5%READ(dsetname="/nodeCoord", vals=xij)
CALL hdf5%DEALLOCATE()

! Test 1: the node of point 2 moved, the node of point 3 did not
BLOCK
  CALL OK(ALL(ABS(xij(:, 1) - [-1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: point 2")
  CALL OK(ALL(ABS(xij(:, 2) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: point 3 unchanged")
END BLOCK

! Test 2: the node of surface 7 moved, the node of surface 5 did not
BLOCK
  CALL OK(ALL(ABS(xij(:, 5) - [0.75_DFP, 0.25_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: surface 5 unchanged")
  CALL OK(ALL(ABS(xij(:, 6) - [0.2_DFP, 0.6_DFP, 0.0_DFP]) .LT. tol), &
          "SetNodeCoord: surface 7")
END BLOCK

CALL msh%DEALLOCATE()

! delete the file written by the test
BLOCK
  INTEGER :: unitno
  OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACCESS="STREAM", &
        FORM="UNFORMATTED", ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END BLOCK
END PROGRAM main
