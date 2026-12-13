!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get all connectivities of an element without allocation
!
! The GetConnectivity_ form with cellCon, faceCon, edgeCon and nodeCon
! fills four vectors and returns the number of entries of each. cellCon
! holds the element number, nodeCon its nodes. The mesh of dimension dim
! (default nsd) is used.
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
  INTEGER(I4B) :: cellCon(4), faceCon(20), edgeCon(20), nodeCon(20)
  INTEGER(I4B) :: tCellCon, tFaceCon, tEdgeCon, tNodeCon

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, group="")

  ! Test 1: element 14 of the surface mesh (default dim = nsd = 2)
  BLOCK
    CALL obj%GetConnectivity_(cellCon=cellCon, faceCon=faceCon, &
                              edgeCon=edgeCon, nodeCon=nodeCon, &
                              tCellCon=tCellCon, tFaceCon=tFaceCon, &
                              tEdgeCon=tEdgeCon, tNodeCon=tNodeCon, &
                              globalElement=14_I4B)
    CALL OK(tCellCon .EQ. 1_I4B .AND. cellCon(1) .EQ. 14_I4B, &
            "cellCon of element 14")
    CALL OK(tNodeCon .EQ. 4_I4B, "tNodeCon of element 14")
    CALL OK(ALL(nodeCon(1:tNodeCon) .EQ. [7, 9, 6, 3]), &
            "nodeCon of element 14")
    CALL OK(tFaceCon .EQ. 4_I4B, "tFaceCon of element 14")
  END BLOCK

  ! Test 2: the same element given by its local number
  BLOCK
    CALL obj%GetConnectivity_(cellCon=cellCon, faceCon=faceCon, &
                              edgeCon=edgeCon, nodeCon=nodeCon, &
                              tCellCon=tCellCon, tFaceCon=tFaceCon, &
                              tEdgeCon=tEdgeCon, tNodeCon=tNodeCon, &
                              globalElement=2_I4B, islocal=math%yes)
    CALL OK(cellCon(1) .EQ. 14_I4B, "local element 2 is element 14")
    CALL OK(ALL(nodeCon(1:tNodeCon) .EQ. [7, 9, 6, 3]), &
            "nodeCon of local element 2")
  END BLOCK

  ! Test 3: line element 6 of the curve mesh (dim = 1)
  BLOCK
    CALL obj%GetConnectivity_(cellCon=cellCon, faceCon=faceCon, &
                              edgeCon=edgeCon, nodeCon=nodeCon, &
                              tCellCon=tCellCon, tFaceCon=tFaceCon, &
                              tEdgeCon=tEdgeCon, tNodeCon=tNodeCon, &
                              globalElement=6_I4B, dim=1_I4B)
    CALL OK(cellCon(1) .EQ. 6_I4B, "cellCon of line element 6")
    CALL OK(tNodeCon .EQ. 2_I4B, "tNodeCon of line element 6")
    CALL OK(ALL(nodeCon(1:tNodeCon) .EQ. [5, 2]), &
            "nodeCon of line element 6")
  END BLOCK

  ! Test 4: vertex connectivity of point element 1 (dim = 0)
  BLOCK
    CALL obj%GetConnectivity_(globalElement=1_I4B, ans=nodeCon, &
                              tsize=tNodeCon, opt="V", dim=0_I4B)
    CALL OK(tNodeCon .EQ. 1_I4B, "a point element has one node")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END PROGRAM main
