!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the nodes of an edge and count the DOF inside entities
!
! Elemdata_GetEdgeConnectivity returns the global nodes of a local edge
! of an element. The edge order is the one of the reference element
! with option 1. For a quadrangle it is [1,2], [4,3], [1,4], [2,3].
!
! Elemdata_GetTotalEdgeDOF, Elemdata_GetTotalFaceDOF and
! Elemdata_GetTotalCellDOF count the DOF inside an edge, a face or the
! cell of an element. They do not count the DOF on the vertices, edges
! or faces that bound the entity.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_GetEdgeConnectivity
  USE Elemdata_Class, ONLY: Elemdata_GetTotalCellDOF
  USE Elemdata_Class, ONLY: Elemdata_GetTotalEdgeDOF
  USE Elemdata_Class, ONLY: Elemdata_GetTotalFaceDOF
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: Hexahedron8
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: Quadrangle4
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: quad, hexa

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=quad, globalElemNum=13_I4B, &
                    globalNodes=[1, 5, 9, 7], name=Quadrangle4)
  CALL Elemdata_Set(obj=hexa, globalElemNum=35_I4B, &
                    globalNodes=[1, 9, 10, 3, 5, 11, 12, 7], &
                    name=Hexahedron8)

  ! Test 1: global nodes of the edges of a quadrangle
  BLOCK
    INTEGER(I4B) :: ans(4), tsize
    CALL Elemdata_GetEdgeConnectivity(obj=quad, ans=ans, tsize=tsize, &
                                      ii=1_I4B)
    CALL OK(tsize .EQ. 2_I4B .AND. ALL(ans(1:2) .EQ. [1, 5]), &
            "GetEdgeConnectivity: edge 1")
    CALL Elemdata_GetEdgeConnectivity(obj=quad, ans=ans, tsize=tsize, &
                                      ii=2_I4B)
    CALL OK(ALL(ans(1:2) .EQ. [7, 9]), "GetEdgeConnectivity: edge 2")
    CALL Elemdata_GetEdgeConnectivity(obj=quad, ans=ans, tsize=tsize, &
                                      ii=4_I4B)
    CALL OK(ALL(ans(1:2) .EQ. [5, 9]), "GetEdgeConnectivity: edge 4")
  END BLOCK

  ! Test 2: DOF inside an edge
  BLOCK
    CALL OK(Elemdata_GetTotalEdgeDOF(obj=quad, ii=1_I4B, order=3_I4B, &
                                     baseContinuity="H1", &
                                     baseInterpolation="LAGR") &
            .EQ. 2_I4B, "GetTotalEdgeDOF: order 3")
    CALL OK(Elemdata_GetTotalEdgeDOF(obj=quad, ii=1_I4B, order=1_I4B, &
                                     baseContinuity="H1", &
                                     baseInterpolation="LAGR") &
            .EQ. 0_I4B, "GetTotalEdgeDOF: order 1")
  END BLOCK

  ! Test 3: DOF inside a face of a hexahedron (a quadrangle)
  BLOCK
    CALL OK(Elemdata_GetTotalFaceDOF(obj=hexa, ii=1_I4B, order=3_I4B, &
                                     baseContinuity="H1", &
                                     baseInterpolation="LAGR") &
            .EQ. 4_I4B, "GetTotalFaceDOF: order 3")
  END BLOCK

  ! Test 4: DOF inside the cell
  BLOCK
    CALL OK(Elemdata_GetTotalCellDOF(obj=quad, order=3_I4B, &
                                     baseContinuity="H1", &
                                     baseInterpolation="LAGR") &
            .EQ. 4_I4B, "GetTotalCellDOF: quadrangle order 3")
    CALL OK(Elemdata_GetTotalCellDOF(obj=hexa, order=2_I4B, &
                                     baseContinuity="H1", &
                                     baseInterpolation="LAGR") &
            .EQ. 1_I4B, "GetTotalCellDOF: hexahedron order 2")
  END BLOCK

  CALL Elemdata_Deallocate(quad)
  CALL Elemdata_Deallocate(hexa)
END PROGRAM main
