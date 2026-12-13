!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy, compare, allocate and deallocate NodeData_
!
! NodeData_Copy copies all data of a node. NodeData_lt and NodeData_eq
! compare two nodes by their global node number. NodeData_SetID sets
! the local node number. NodeData_Deallocate resets the node.
! NodeData_SetTotal... allocate the lists of a node, and the
! NodeData_Set... routines (globalNodes, extraGlobalNodes,
! globalElements) fill them. NodeData_Pointer allocates a new node.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE NodeData_Class, ONLY: BOUNDARY_NODE
  USE NodeData_Class, ONLY: INTERNAL_NODE
  USE NodeData_Class, ONLY: NodeData_
  USE NodeData_Class, ONLY: NodeData_Copy
  USE NodeData_Class, ONLY: NodeData_Deallocate
  USE NodeData_Class, ONLY: NodeData_eq
  USE NodeData_Class, ONLY: NodeData_GetExtraGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetGlobalElements
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodeNum
  USE NodeData_Class, ONLY: NodeData_GetGlobalNodes
  USE NodeData_Class, ONLY: NodeData_GetLocalNodeNum
  USE NodeData_Class, ONLY: NodeData_GetNodeType
  USE NodeData_Class, ONLY: NodeData_GetTotalGlobalNodes
  USE NodeData_Class, ONLY: NodeData_lt
  USE NodeData_Class, ONLY: NodeData_Pointer
  USE NodeData_Class, ONLY: NodeData_Set
  USE NodeData_Class, ONLY: NodeData_SetExtraGlobalNodes
  USE NodeData_Class, ONLY: NodeData_SetGlobalElements
  USE NodeData_Class, ONLY: NodeData_SetGlobalNodes
  USE NodeData_Class, ONLY: NodeData_SetID
  USE NodeData_Class, ONLY: NodeData_SetTotalExtraGlobalNodes
  USE NodeData_Class, ONLY: NodeData_SetTotalGlobalElements
  USE NodeData_Class, ONLY: NodeData_SetTotalGlobalNodes
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(NodeData_) :: obj1, obj2

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL NodeData_Set(obj=obj1, globalNodeNum=3_I4B, localNodeNum=1_I4B, &
                    nodeType=BOUNDARY_NODE, globalNodes=[1, 2], &
                    nodeCoord=[1.0_DFP, 0.0_DFP, 0.0_DFP])

  ! Test 1: copy
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL NodeData_Copy(obj1=obj2, obj2=obj1)
    CALL NodeData_GetGlobalNodes(obj=obj2, ans=buf, tsize=tsize)
    CALL OK(NodeData_GetGlobalNodeNum(obj2) .EQ. 3_I4B, "Copy: number")
    CALL OK(NodeData_GetNodeType(obj2) .EQ. BOUNDARY_NODE, "Copy: type")
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 2]), "Copy: globalNodes")
  END BLOCK

  ! Test 2: compare by global node number
  BLOCK
    CALL OK(NodeData_eq(obj1, obj2), "eq: same number")
    CALL NodeData_Set(obj=obj2, globalNodeNum=5_I4B)
    CALL OK(.NOT. NodeData_eq(obj1, obj2), "eq: other number")
    CALL OK(NodeData_lt(obj1, obj2), "lt: 3 < 5")
    CALL OK(.NOT. NodeData_lt(obj2, obj1), "lt: not 5 < 3")
  END BLOCK

  ! Test 3: SetID sets the local node number
  BLOCK
    CALL NodeData_SetID(obj2, 7_I4B)
    CALL OK(NodeData_GetLocalNodeNum(obj2) .EQ. 7_I4B, "SetID")
  END BLOCK

  ! Test 4: Deallocate resets the node
  BLOCK
    CALL NodeData_Deallocate(obj2)
    CALL OK(NodeData_GetGlobalNodeNum(obj2) .EQ. 0_I4B, &
            "Deallocate: number")
    CALL OK(NodeData_GetNodeType(obj2) .EQ. INTERNAL_NODE, &
            "Deallocate: type")
  END BLOCK

  ! Test 5: allocate the lists, then fill them
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL NodeData_SetTotalGlobalNodes(obj2, 3_I4B)
    CALL NodeData_SetTotalExtraGlobalNodes(obj2, 1_I4B)
    CALL NodeData_SetTotalGlobalElements(obj2, 2_I4B)
    CALL OK(NodeData_GetTotalGlobalNodes(obj2) .EQ. 3_I4B, &
            "SetTotalGlobalNodes")

    CALL NodeData_SetGlobalNodes(obj2, [4, 5, 6])
    CALL NodeData_GetGlobalNodes(obj=obj2, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [4, 5, 6]), "SetGlobalNodes")

    CALL NodeData_SetExtraGlobalNodes(obj2, [9])
    CALL NodeData_GetExtraGlobalNodes(obj=obj2, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 1_I4B .AND. buf(1) .EQ. 9_I4B, &
            "SetExtraGlobalNodes")

    CALL NodeData_SetGlobalElements(obj2, [11, 12])
    CALL NodeData_GetGlobalElements(obj=obj2, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [11, 12]), "SetGlobalElements")
  END BLOCK

  ! Test 6: Pointer allocates a new node with default data
  BLOCK
    CLASS(NodeData_), POINTER :: ptr
    LOGICAL(LGT) :: isok
    ptr => NodeData_Pointer()
    isok = ASSOCIATED(ptr)
    CALL OK(isok, "Pointer: associated")
    IF (isok) THEN
      CALL OK(NodeData_GetGlobalNodeNum(ptr) .EQ. 0_I4B, &
              "Pointer: default number")
      DEALLOCATE (ptr)
    END IF
  END BLOCK

  CALL NodeData_Deallocate(obj1)
  CALL NodeData_Deallocate(obj2)
END PROGRAM main
