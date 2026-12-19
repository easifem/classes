!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the data of a NodeData_
!
! NodeData_Set sets any of the data of a node: global and local
! number, node type, coordinates, the nodes and elements around the
! node, and the extra nodes. The NodeData_Get... routines read them
! back. The NodeData_Set... routines set one item.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE NodeData_Class, ONLY: BOUNDARY_NODE
  USE NodeData_Class, ONLY: INTERNAL_NODE
  USE NodeData_Class, ONLY: NodeData_
  USE NodeData_Class, ONLY: NodeData_GetExtraGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodeNum
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodes2
  USE NodeData_Class, ONLY: NodeData_GetLocalNodeNum
  USE NodeData_Class, ONLY: NodeData_GetNodeNum
  USE NodeData_Class, ONLY: NodeData_GetNodeCoord
  USE NodeData_Class, ONLY: NodeData_GetNodeType
  USE NodeData_Class, ONLY: NodeData_GetTotalExtraGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetTotalGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetTotalGlobalNodes
  USE NodeData_Class, ONLY: NodeData_Set
  USE NodeData_Class, ONLY: NodeData_SetGlobalNodeNum
  USE NodeData_Class, ONLY: NodeData_SetLocalNodeNum
  USE NodeData_Class, ONLY: NodeData_SetNodeCoord
  USE NodeData_Class, ONLY: NodeData_SetNodeType
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(NodeData_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL NodeData_Set(obj=obj, globalNodeNum=9_I4B, localNodeNum=5_I4B, &
                    nodeType=BOUNDARY_NODE, globalNodes=[5, 7, 8, 6], &
                    globalElements=[13, 14, 15, 16], &
                    extraGlobalNodes=[1, 2], &
                    nodeCoord=[0.5_DFP, 0.5_DFP, 0.0_DFP])

  ! Test 1: node numbers and node type
  BLOCK
    CALL OK(NodeData_GetGlobalNodeNum(obj) .EQ. 9_I4B, "global number")
    CALL OK(NodeData_GetLocalNodeNum(obj) .EQ. 5_I4B, "local number")
    CALL OK(NodeData_GetNodeNum(obj, islocal=.FALSE.) .EQ. 9_I4B, &
            "GetNodeNum: global")
    CALL OK(NodeData_GetNodeNum(obj, islocal=.TRUE.) .EQ. 5_I4B, &
            "GetNodeNum: local")
    CALL OK(NodeData_GetNodeType(obj) .EQ. BOUNDARY_NODE, "node type")
  END BLOCK

  ! Test 2: coordinates
  BLOCK
    REAL(DFP) :: x(3)
    INTEGER(I4B) :: tsize
    CALL NodeData_GetNodeCoord(obj=obj, ans=x, tsize=tsize)
    CALL OK(tsize .EQ. 3_I4B, "GetNodeCoord: tsize")
    CALL OK(ALL(ABS(x - [0.5_DFP, 0.5_DFP, 0.0_DFP]) .LT. tol), &
            "GetNodeCoord: values")
  END BLOCK

  ! Test 3: nodes and elements around the node
  BLOCK
    INTEGER(I4B) :: buf(10), tsize
    CALL OK(NodeData_GetTotalGlobalNodes(obj) .EQ. 4_I4B, &
            "GetTotalGlobalNodes")
    CALL OK(NodeData_GetTotalExtraGlobalNodes(obj) .EQ. 2_I4B, &
            "GetTotalExtraGlobalNodes")
    CALL OK(NodeData_GetTotalGlobalElements(obj) .EQ. 4_I4B, &
            "GetTotalGlobalElements")

    CALL NodeData_GetGlobalNodes(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [5, 7, 8, 6]), "GetGlobalNodes")

    CALL NodeData_GetExtraGlobalNodes(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 2]), "GetExtraGlobalNodes")

    ! GetGlobalNodes2 returns the nodes followed by the extra nodes
    CALL NodeData_GetGlobalNodes2(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [5, 7, 8, 6, 1, 2]), &
            "GetGlobalNodes2")

    CALL NodeData_GetGlobalElements(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [13, 14, 15, 16]), &
            "GetGlobalElements")
  END BLOCK

  ! Test 4: set one item at a time
  BLOCK
    REAL(DFP) :: x(3)
    INTEGER(I4B) :: tsize
    CALL NodeData_SetGlobalNodeNum(obj, 20_I4B)
    CALL NodeData_SetLocalNodeNum(obj, 2_I4B)
    CALL NodeData_SetNodeType(obj, INTERNAL_NODE)
    CALL NodeData_SetNodeCoord(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP])
    CALL NodeData_GetNodeCoord(obj=obj, ans=x, tsize=tsize)
    CALL OK(NodeData_GetGlobalNodeNum(obj) .EQ. 20_I4B, &
            "SetGlobalNodeNum")
    CALL OK(NodeData_GetLocalNodeNum(obj) .EQ. 2_I4B, "SetLocalNodeNum")
    CALL OK(NodeData_GetNodeType(obj) .EQ. INTERNAL_NODE, "SetNodeType")
    CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
            "SetNodeCoord")
  END BLOCK

END PROGRAM main
