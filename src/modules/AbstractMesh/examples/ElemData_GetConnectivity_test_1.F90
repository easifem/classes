!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the vertex, edge, face and cell connectivity of an element
!
! Elemdata_GetConnectivity returns one kind of connectivity, chosen by
! opt: "V" vertex, "E" edge, "F" face, "C" cell, "A" all of them.
! Elemdata_GetConnectivity2 returns all kinds in separate arrays.
! The element is element 35 of a mesh of Hexahedron8 elements. The edge
! and face numbers below are made up for the test.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_GetConnectivity
  USE Elemdata_Class, ONLY: Elemdata_GetConnectivity2
  USE Elemdata_Class, ONLY: Elemdata_GetEdge
  USE Elemdata_Class, ONLY: Elemdata_GetFace
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalEdgeNumber
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalEdges
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalFaceNumber
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalFaces
  USE Elemdata_Class, ONLY: Elemdata_GetTotalGlobalEdges
  USE Elemdata_Class, ONLY: Elemdata_GetTotalGlobalFaces
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: Hexahedron8
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj
  INTEGER(I4B), PARAMETER :: nodes(8) = [1, 9, 10, 3, 5, 11, 12, 7]
  INTEGER(I4B), PARAMETER :: edges(12) = [101, 102, 103, 104, 105, 106, &
                                           107, 108, 109, 110, 111, 112]
  INTEGER(I4B), PARAMETER :: faces(6) = [201, 202, 203, 204, 205, 206]

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj, globalElemNum=35_I4B, localElemNum=1_I4B, &
                    globalNodes=nodes, globalEdges=edges, &
                    globalFaces=faces, name=Hexahedron8)

  ! Test 1: one kind of connectivity at a time
  BLOCK
    INTEGER(I4B) :: con(32), tsize(5)
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(1))
    CALL OK(ALL(con(1:8) .EQ. nodes), "GetConnectivity: default is V")
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(2), &
                                  opt="v")
    CALL OK(ALL(con(1:8) .EQ. nodes), "GetConnectivity: v")
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(3), &
                                  opt="E")
    CALL OK(ALL(con(1:12) .EQ. edges), "GetConnectivity: E")
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(4), &
                                  opt="F")
    CALL OK(ALL(con(1:6) .EQ. faces), "GetConnectivity: F")
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(5), &
                                  opt="C")
    CALL OK(con(1) .EQ. 35_I4B, "GetConnectivity: C")
    CALL OK(ALL(tsize .EQ. [8, 8, 12, 6, 1]), "GetConnectivity: tsize")
    tsize(1) = 99_I4B
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize(1), &
                                  opt="X")
    CALL OK(tsize(1) .EQ. 0_I4B, "GetConnectivity: unknown opt")
  END BLOCK

  ! Test 2: all connectivity in one array: V, E, F, then C
  BLOCK
    INTEGER(I4B) :: con(32), tsize
    CALL Elemdata_GetConnectivity(obj=obj, con=con, tsize=tsize, opt="A")
    CALL OK(tsize .EQ. 27_I4B, "GetConnectivity: A size")
    CALL OK(ALL(con(1:8) .EQ. nodes), "GetConnectivity: A vertex")
    CALL OK(ALL(con(9:20) .EQ. edges), "GetConnectivity: A edge")
    CALL OK(ALL(con(21:26) .EQ. faces), "GetConnectivity: A face")
    CALL OK(con(27) .EQ. 35_I4B, "GetConnectivity: A cell")
  END BLOCK

  ! Test 3: all connectivity in separate arrays
  BLOCK
    INTEGER(I4B) :: cellCon(1), faceCon(6), edgeCon(12), nodeCon(8), &
                    tCell, tFace, tEdge, tNode
    CALL Elemdata_GetConnectivity2(obj=obj, cellCon=cellCon, &
                                   faceCon=faceCon, edgeCon=edgeCon, &
                                   nodeCon=nodeCon, tCellCon=tCell, &
                                   tFaceCon=tFace, tEdgeCon=tEdge, &
                                   tNodeCon=tNode)
    CALL OK(ALL([tCell, tFace, tEdge, tNode] .EQ. [1, 6, 12, 8]), &
            "GetConnectivity2: sizes")
    CALL OK(cellCon(1) .EQ. 35_I4B, "GetConnectivity2: cell")
    CALL OK(ALL(faceCon .EQ. faces), "GetConnectivity2: face")
    CALL OK(ALL(edgeCon .EQ. edges), "GetConnectivity2: edge")
    CALL OK(ALL(nodeCon .EQ. nodes), "GetConnectivity2: node")
  END BLOCK

  ! Test 4: global edges and faces, as lists and one by one
  BLOCK
    INTEGER(I4B) :: buf(12), tsize
    CALL Elemdata_GetGlobalEdges(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 12_I4B .AND. ALL(buf .EQ. edges), &
            "GetGlobalEdges")
    CALL Elemdata_GetGlobalFaces(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 6_I4B .AND. ALL(buf(1:6) .EQ. faces), &
            "GetGlobalFaces")
    CALL OK(Elemdata_GetTotalGlobalEdges(obj) .EQ. 12_I4B, &
            "GetTotalGlobalEdges")
    CALL OK(Elemdata_GetTotalGlobalFaces(obj) .EQ. 6_I4B, &
            "GetTotalGlobalFaces")
    CALL OK(Elemdata_GetGlobalEdgeNumber(obj, 4_I4B) .EQ. 104_I4B, &
            "GetGlobalEdgeNumber")
    CALL OK(Elemdata_GetGlobalFaceNumber(obj, 3_I4B) .EQ. 203_I4B, &
            "GetGlobalFaceNumber")
    CALL OK(Elemdata_GetEdge(obj, 12_I4B) .EQ. 112_I4B, "GetEdge")
    CALL OK(Elemdata_GetFace(obj, 6_I4B) .EQ. 206_I4B, "GetFace")
  END BLOCK

  CALL Elemdata_Deallocate(obj)
END PROGRAM main
