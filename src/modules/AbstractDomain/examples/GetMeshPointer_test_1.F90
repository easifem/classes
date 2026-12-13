!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a pointer to the mesh of a dimension
!
! GetMeshPointer returns the mesh of dimension dim, or the mesh of
! dimension nsd if dim is absent. The pointer is not associated if the
! domain has no mesh of that dimension.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements, eight Line2 elements and four Point elements.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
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
CLASS(AbstractMesh_), POINTER :: mesh

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: without dim the mesh of dimension nsd is returned
BLOCK
  mesh => obj%GetMeshPointer()
  CALL OK(mesh%GetXidimension() .EQ. 2_I4B, "default is nsd")
  CALL OK(mesh%GetTotalElements() .EQ. 4_I4B, "surface mesh")
END BLOCK

! Test 2: the meshes of dimension 1 and 0
BLOCK
  mesh => obj%GetMeshPointer(dim=1_I4B)
  CALL OK(mesh%GetTotalElements() .EQ. 8_I4B, "curve mesh")
  mesh => obj%GetMeshPointer(dim=0_I4B)
  CALL OK(mesh%GetTotalElements() .EQ. 4_I4B, "point mesh")
END BLOCK

! Test 3: no mesh of dimension 3 in a 2D domain
BLOCK
  mesh => obj%GetMeshPointer(dim=3_I4B)
  CALL OK(.NOT. ASSOCIATED(mesh), "no volume mesh")
END BLOCK

mesh => NULL()
CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
