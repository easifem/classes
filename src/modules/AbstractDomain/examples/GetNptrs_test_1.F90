!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node numbers of a mesh
!
! GetNptrs returns the global node numbers of the mesh of dimension
! dim. GetNptrs_ writes them without allocation. GetInternalNptrs
! returns the internal nodes of the mesh.
!
! The mesh very_small_quad4_mesh.h5 is the unit square. Node 9 is the
! only internal node of the surface mesh:
!
!   3 ---- 6 ---- 4
!   |      |      |
!   7 ---- 9 ---- 8
!   |      |      |
!   1 ---- 5 ---- 2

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

! Test 1: GetNptrs of the surface and curve meshes
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nodes(:)
  nodes = obj%GetNptrs(dim=2_I4B)
  CALL OK(ALL(nodes .EQ. [1, 2, 3, 4, 5, 6, 7, 8, 9]), "surface mesh")
  nodes = obj%GetNptrs(dim=1_I4B)
  CALL OK(ALL(nodes .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), "curve mesh")
END BLOCK

! Test 2: GetNptrs_ without allocation
BLOCK
  INTEGER(I4B) :: buf(20), tsize
  CALL obj%GetNptrs_(nptrs=buf, dim=1_I4B, tsize=tsize)
  CALL OK(tsize .EQ. 8_I4B, "GetNptrs_ tsize")
  CALL OK(ALL(buf(1:tsize) .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
          "GetNptrs_ nodes")
END BLOCK

! Test 3: GetInternalNptrs
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nodes(:)
  nodes = obj%GetInternalNptrs(dim=2_I4B)
  CALL OK(ALL(nodes .EQ. [9]), "GetInternalNptrs")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
