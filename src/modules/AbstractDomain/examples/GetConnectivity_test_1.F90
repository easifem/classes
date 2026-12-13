!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the connectivity and the number of nodes of an element
!
! GetConnectivity returns the node numbers of an element of the mesh
! of dimension dim (default nsd). GetConnectivity_ writes them without
! allocation. GetNNE returns their number.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16), eight Line2 elements (5 to 12) on
! the boundary curves, four Point elements (1 to 4), and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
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

! Test 1: GetConnectivity in the meshes of dimension 2 and 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: con(:)
  con = obj%GetConnectivity(globalElement=14_I4B)
  CALL OK(ALL(con .EQ. [7, 9, 6, 3]), "element 14")
  con = obj%GetConnectivity(globalElement=6_I4B, dim=1_I4B)
  CALL OK(ALL(con .EQ. [5, 2]), "line element 6")
END BLOCK

! Test 2: GetNNE
BLOCK
  CALL OK(obj%GetNNE(13_I4B) .EQ. 4_I4B, "GetNNE")
  CALL OK(obj%GetNNE(6_I4B, dim=1_I4B) .EQ. 2_I4B, "GetNNE dim=1")
END BLOCK

! Test 3: GetConnectivity_ writes the vertex nodes without allocation
BLOCK
  INTEGER(I4B) :: buf(20), tsize
  CALL obj%GetConnectivity_(globalElement=13_I4B, ans=buf, &
                            tsize=tsize, opt="V")
  CALL OK(tsize .EQ. 4_I4B, "GetConnectivity_ tsize")
  CALL OK(ALL(buf(1:tsize) .EQ. [1, 5, 9, 7]), "GetConnectivity_")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
