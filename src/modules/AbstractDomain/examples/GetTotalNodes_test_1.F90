!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of nodes of the domain and of its meshes
!
! Without dim, GetTotalNodes returns the number of nodes of the
! domain. With dim, it returns the number of nodes of the mesh of
! dimension dim. The operator .tNodes. calls GetTotalNodes.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes: eight on the boundary curves and four at the corners.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: GetTotalNodes of the domain and of each mesh
BLOCK
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "domain")
  CALL OK(obj%GetTotalNodes(dim=2_I4B) .EQ. 9_I4B, "surface mesh")
  CALL OK(obj%GetTotalNodes(dim=1_I4B) .EQ. 8_I4B, "curve mesh")
  CALL OK(obj%GetTotalNodes(dim=0_I4B) .EQ. 4_I4B, "point mesh")
END BLOCK

! Test 2: no mesh of dimension 3 gives zero
BLOCK
  CALL OK(obj%GetTotalNodes(dim=3_I4B) .EQ. 0_I4B, "no volume mesh")
END BLOCK

! Test 3: the operator .tNodes.
BLOCK
  CALL OK((.tNodes.obj) .EQ. 9_I4B, ".tNodes. obj")
  CALL OK((obj.tNodes.1_I4B) .EQ. 8_I4B, "obj .tNodes. dim")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
