!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Element topologies of a mesh read from a group
!
! GetParam returns the number of elements of each topology
! (tElements_topology_wise) and the number of topologies
! (tElemTopologies). A mesh read by group must give the same values as
! the mesh read by dimension.
!
! The mesh small_hexa8_mesh.h5 is the unit cube with two Hexahedron8
! elements in one volume. The hexahedron is topology 6.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
INTEGER(I4B), PARAMETER :: expected(8) = [0, 0, 0, 0, 0, 2, 0, 0]
TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()

! Test 1: read by dimension
CALL obj%Initiate(hdf5=meshfile, DIM=3_I4B)
CALL CheckTopology("dim")
CALL obj%DEALLOCATE()

! Test 2: read by group
CALL obj%Initiate(hdf5=meshfile, group="/volumeEntities_1")
CALL CheckTopology("group")
CALL obj%DEALLOCATE()

CALL meshfile%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                             CheckTopology
!----------------------------------------------------------------------------

SUBROUTINE CheckTopology(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  INTEGER(I4B) :: counts(8), tTopo

  CALL obj%GetParam(tElements_topology_wise=counts, tElemTopologies=tTopo)
  CALL OK(ALL(counts .EQ. expected), msg//": elements of each topology")
  CALL OK(tTopo .EQ. 1_I4B, msg//": number of topologies")
END SUBROUTINE CheckTopology

END PROGRAM main
