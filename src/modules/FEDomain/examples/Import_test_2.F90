!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a 3D domain with two volume entities
!
! For nsd = 3, Import makes the volume, surface, curve and point
! meshes, and GetMeshPointer without dim returns the volume mesh.
!
! The mesh very_small_hexa8_mesh_two_region.h5 is [0, 2] x [0, 1] x
! [0, 1] with 20 nodes and two volume entities. Volume entity 1 has the
! Hexahedron8 elements 60 and 61, entity 2 has 62 and 63. The mesh
! also has 19 Quadrangle4 elements (41 to 59), 28 Line2 elements (13 to
! 40) and 12 Point elements (1 to 12). Element 60 has the nodes
! 1, 13, 15, 4, 7, 17, 19, 10.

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
    "./meshdata/very_small_hexa8_mesh_two_region.h5"
  TYPE(HDF5File_) :: meshfile
  TYPE(FEDomain_) :: obj
  CLASS(AbstractMesh_), POINTER :: mesh

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()

  CALL obj%IMPORT(hdf5=meshfile, group="")

  ! Test 1: domain data
  BLOCK
    CALL OK(obj%IsInitiated(), "IsInitiated")
    CALL OK(obj%GetNSD() .EQ. 3_I4B, "GetNSD")
    CALL OK(obj%GetTotalNodes() .EQ. 20_I4B, "GetTotalNodes")
  END BLOCK

  ! Test 2: the default mesh is the volume mesh
  BLOCK
    mesh => obj%GetMeshPointer()
    CALL OK(ASSOCIATED(mesh), "default mesh is associated")
    CALL OK(mesh%GetXidimension() .EQ. 3_I4B, "default mesh is 3D")
    CALL OK(mesh%GetTotalElements() .EQ. 4_I4B, "volume elements")
  END BLOCK

  ! Test 3: the meshes of lower dimension
  BLOCK
    mesh => obj%GetMeshPointer(dim=2_I4B)
    CALL OK(mesh%GetTotalElements() .EQ. 19_I4B, "surface elements")
    mesh => obj%GetMeshPointer(dim=1_I4B)
    CALL OK(mesh%GetTotalElements() .EQ. 28_I4B, "curve elements")
    mesh => obj%GetMeshPointer(dim=0_I4B)
    CALL OK(mesh%GetTotalElements() .EQ. 12_I4B, "point elements")
    mesh => NULL()
  END BLOCK

  ! Test 4: connectivity and vertex nodes in the volume mesh
  BLOCK
    INTEGER(I4B) :: buf(20), tsize

    CALL obj%GetConnectivity_(globalElement=60_I4B, ans=buf, &
                              tsize=tsize, opt="V", dim=3_I4B)
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 13, 15, 4, 7, 17, 19, 10]), &
            "connectivity of element 60")
    CALL OK(obj%GetTotalVertexNodes(dim=3_I4B, entityNum=1_I4B) &
            .EQ. 12_I4B, "vertex nodes of volume entity 1")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END PROGRAM main
