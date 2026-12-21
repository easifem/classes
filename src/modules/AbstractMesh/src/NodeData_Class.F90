! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE NodeData_Class
USE AppendUtility, ONLY: Expand
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP, I4B, LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: NodeData_
PUBLIC :: NodeDataPointer_
PUBLIC :: NodeData_Pointer
PUBLIC :: NodeData_Display
PUBLIC :: NodeData_Deallocate
PUBLIC :: NodeData_lt
PUBLIC :: NodeData_eq
PUBLIC :: NodeData_SetID
PUBLIC :: NodeData_Copy
PUBLIC :: NodeData_GetGlobalNodeNum
PUBLIC :: NodeData_GetLocalNodeNum
PUBLIC :: NodeData_GetNodeNum
PUBLIC :: NodeData_GetNodeType
PUBLIC :: NodeData_GetTotalGlobalNodes
PUBLIC :: NodeData_GetTotalExtraGlobalNodes
PUBLIC :: NodeData_GetTotalGlobalElements
PUBLIC :: NodeData_GetNodeCoord
PUBLIC :: NodeData_GetGlobalNodes
PUBLIC :: NodeData_GetExtraGlobalNodes
PUBLIC :: NodeData_GetGlobalNodes2
PUBLIC :: NodeData_GetGlobalElements
PUBLIC :: NodeData_SetGlobalNodeNum
PUBLIC :: NodeData_SetLocalNodeNum
PUBLIC :: NodeData_SetNodeType
PUBLIC :: NodeData_SetTotalGlobalNodes
PUBLIC :: NodeData_SetTotalExtraGlobalNodes
PUBLIC :: NodeData_SetTotalGlobalElements
PUBLIC :: NodeData_SetNodeCoord
PUBLIC :: NodeData_SetGlobalNodes
PUBLIC :: NodeData_SetExtraGlobalNodes
PUBLIC :: NodeData_SetGlobalElements
PUBLIC :: NodeData_Set
PUBLIC :: NodeData_ExpandGlobalElements
PUBLIC :: NodeData_ExpandGlobalNodes
PUBLIC :: NodeData_GetPointerToGlobalElements

PUBLIC :: TypeNode
PUBLIC :: Display

INTEGER(I4B), PARAMETER, PUBLIC :: INTERNAL_NODE = 1
INTEGER(I4B), PARAMETER, PUBLIC :: BOUNDARY_NODE = -1
INTEGER(I4B), PARAMETER, PUBLIC :: DOMAIN_BOUNDARY_NODE = -2
INTEGER(I4B), PARAMETER, PUBLIC :: GHOST_NODE = -3

INTERFACE Display
  MODULE PROCEDURE NodeData_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                                 NodeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-26
! summary: Data type for storing node data

TYPE :: NodeData_
  PRIVATE
  INTEGER(I4B) :: globalNodeNum = 0
  !! Global node number
  INTEGER(I4B) :: localNodeNum = 0
  !! local node number
  INTEGER(I4B) :: nodeType = INTERNAL_NODE
  !! node type; `INTERNAL_NODE`, `BOUNDARY_NODE`, `DOMAIN_BOUNDARY_NODE`
  REAL(DFP) :: nodeCoord(3) = 0.0_DFP
  !! node coordinates
  INTEGER(I4B), ALLOCATABLE :: globalNodes(:)
    !! It contains the global node number surrouding the node
    !! It does not contain self global node number
  INTEGER(I4B), ALLOCATABLE :: extraGlobalNodes(:)
    !! These global nodes required in facet-element-data
  INTEGER(I4B), ALLOCATABLE :: globalElements(:)
    !! It contains the global element number surrounding the node
END TYPE NodeData_

!----------------------------------------------------------------------------
!                                                         NodeDataPointer_
!----------------------------------------------------------------------------

TYPE :: NodeDataPointer_
  CLASS(NodeData_), POINTER :: ptr => NULL()
END TYPE NodeDataPointer_

!----------------------------------------------------------------------------
!                                                             NodeDataType_
!----------------------------------------------------------------------------

TYPE :: NodeDataType_
  INTEGER(I4B) :: internal = INTERNAL_NODE
  INTEGER(I4B) :: boundary = BOUNDARY_NODE
  INTEGER(I4B) :: domainBoundary = DOMAIN_BOUNDARY_NODE
  INTEGER(I4B) :: ghost = GHOST_NODE
END TYPE NodeDataType_

TYPE(NodeDataType_), PARAMETER :: TypeNode = NodeDataType_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!                                                           GetGlobalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the global node number
!
! Returns the global node number of the node.
!
! Returns:
!   ans : INTEGER(I4B) - global node number
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_GetLocalNodeNum]]

PURE FUNCTION NodeData_GetGlobalNodeNum(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! global node number
  ans = obj%globalNodeNum
END FUNCTION NodeData_GetGlobalNodeNum

!----------------------------------------------------------------------------
!                                                           GetGlobalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the local node number
!
! Returns the local node number of the node.
!
! Returns:
!   ans : INTEGER(I4B) - local node number
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_GetGlobalNodeNum]]

PURE FUNCTION NodeData_GetLocalNodeNum(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! local node number
  ans = obj%localNodeNum
END FUNCTION NodeData_GetLocalNodeNum

!----------------------------------------------------------------------------
!                                                           GetGlobalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the local or the global node number
!
! Returns the local node number if `islocal` is `.TRUE.`.
! Otherwise it returns the global node number.
!
! Returns:
!   ans : INTEGER(I4B) - local or global node number
!
! Changes:
!   - 2026-12-20: The function is public.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_GetGlobalNodeNum]], [[NodeData_GetLocalNodeNum]]

PURE FUNCTION NodeData_GetNodeNum(obj, islocal) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  LOGICAL(LGT), INTENT(IN) :: islocal
  !! if `.TRUE.`, return the local node number
  INTEGER(I4B) :: ans
  !! local or global node number

  IF (islocal) THEN
    ans = obj%localNodeNum
  ELSE
    ans = obj%globalNodeNum
  END IF

END FUNCTION NodeData_GetNodeNum

!----------------------------------------------------------------------------
!                                                           GetGlobalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the type of the node
!
! Returns the type of the node.
! The value is `INTERNAL_NODE`, `BOUNDARY_NODE` or
! `DOMAIN_BOUNDARY_NODE`.
!
! Returns:
!   ans : INTEGER(I4B) - node type
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)

PURE FUNCTION NodeData_GetNodeType(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! node type
  ans = obj%nodeType
END FUNCTION NodeData_GetNodeType

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of global nodes around the node
!
! Returns the number of global nodes around the node.
! This is the size of `obj%globalNodes`.
!
! @note
! Allocate `obj%globalNodes` before the call.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of global nodes
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_GetGlobalNodes]]

PURE FUNCTION NodeData_GetTotalGlobalNodes(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! number of global nodes
  ans = SIZE(obj%globalNodes)
END FUNCTION NodeData_GetTotalGlobalNodes

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of extra global nodes of the node
!
! Returns the number of extra global nodes of the node.
! This is the size of `obj%extraGlobalNodes`.
!
! @note
! Allocate `obj%extraGlobalNodes` before the call.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of extra global nodes
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_GetExtraGlobalNodes]]

PURE FUNCTION NodeData_GetTotalExtraGlobalNodes(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! number of extra global nodes
  ans = SIZE(obj%extraGlobalNodes)
END FUNCTION NodeData_GetTotalExtraGlobalNodes

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of global elements around the node
!
! Returns the number of global elements around the node.
! This is the size of `obj%globalElements`.
!
! @note
! Allocate `obj%globalElements` before the call.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of global elements
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_ExpandGlobalElements_test_1.F90)

PURE FUNCTION NodeData_GetTotalGlobalElements(obj) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B) :: ans
  !! number of global elements
  ans = SIZE(obj%globalElements)
END FUNCTION NodeData_GetTotalGlobalElements

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the node coordinates into `ans`
!
! Copies the coordinates of the node into `ans`.
! It always copies three values, so `tsize` is 3.
! Unused components are zero.
!
! @note
! `ans` must hold at least three values.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)

PURE SUBROUTINE NodeData_GetNodeCoord(obj, ans, tsize)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! coordinates, `ans(1:tsize)` receives them
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of values copied, always 3
  tsize = SIZE(obj%nodeCoord)
  ans(1:tsize) = obj%nodeCoord(1:tsize)
END SUBROUTINE NodeData_GetNodeCoord

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the global nodes around the node into `ans`
!
! Copies `obj%globalNodes` into `ans`.
! These are the global node numbers around the node.
! They do not include the node itself.
! The routine does not allocate `ans`.
!
! @note
! Allocate `obj%globalNodes` before the call.
! `ans` must be at least as large as `obj%globalNodes`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
! - [test 3](|classes|AbstractMesh/examples/NodeData_ExpandGlobalElements_test_1.F90)
!
! See also: [[NodeData_GetTotalGlobalNodes]]

PURE SUBROUTINE NodeData_GetGlobalNodes(obj, ans, tsize)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global node numbers, `ans(1:tsize)` receives them
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of values copied

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalNodes)
  DO ii = 1, tsize
    ans(ii) = obj%globalNodes(ii)
  END DO
END SUBROUTINE NodeData_GetGlobalNodes

!----------------------------------------------------------------------------
!                                                       GetExtraGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the extra global nodes of the node into `ans`
!
! Copies `obj%extraGlobalNodes` into `ans`.
! The facet-element data needs these extra nodes.
! The routine does not allocate `ans`.
!
! @note
! Allocate `obj%extraGlobalNodes` before the call.
! `ans` must be at least as large as `obj%extraGlobalNodes`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_GetTotalExtraGlobalNodes]]

PURE SUBROUTINE NodeData_GetExtraGlobalNodes(obj, ans, tsize)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! extra global node numbers, `ans(1:tsize)` receives them
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of values copied

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%extraGlobalNodes)
  DO ii = 1, tsize
    ans(ii) = obj%extraGlobalNodes(ii)
  END DO
END SUBROUTINE NodeData_GetExtraGlobalNodes

!----------------------------------------------------------------------------
!                                                       GetExtraGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-15
! summary: Copies the global nodes and the extra global nodes into `ans`
!
! Copies `obj%globalNodes` into `ans`.
! It then copies `obj%extraGlobalNodes` after them.
! The routine does not allocate `ans`.
!
! @note
! Allocate both arrays before the call.
! `ans` must hold both of them.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_GetGlobalNodes]], [[NodeData_GetExtraGlobalNodes]]

PURE SUBROUTINE NodeData_GetGlobalNodes2(obj, ans, tsize)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global nodes followed by extra global nodes, `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! total number of values copied

  INTEGER(I4B) :: ii, tsize0

  tsize0 = SIZE(obj%globalNodes)

  DO ii = 1, tsize0
    ans(ii) = obj%globalNodes(ii)
  END DO

  tsize = SIZE(obj%extraGlobalNodes)
  DO ii = 1, tsize
    ans(ii + tsize0) = obj%extraGlobalNodes(ii)
  END DO

  tsize = tsize0 + tsize
END SUBROUTINE NodeData_GetGlobalNodes2

!----------------------------------------------------------------------------
!                                                           GetGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the global elements around the node into `ans`
!
! Copies `obj%globalElements` into `ans`.
! These are the global element numbers around the node.
! The routine does not allocate `ans`.
!
! @note
! Allocate `obj%globalElements` before the call.
! `ans` must be at least as large as `obj%globalElements`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_GetTotalGlobalElements]]

PURE SUBROUTINE NodeData_GetGlobalElements(obj, ans, tsize)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global element numbers, `ans(1:tsize)` receives them
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of values copied

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalElements)
  DO ii = 1, tsize
    ans(ii) = obj%globalElements(ii)
  END DO
END SUBROUTINE NodeData_GetGlobalElements

!----------------------------------------------------------------------------
!                                                                     Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2024-01-31
! summary:  Copies a node
!
! Copies all data of `obj2` into `obj1`.
! It skips each array that `obj2` has not allocated.
! The matching array of `obj1` then stays as it was.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)

SUBROUTINE NodeData_Copy(obj1, obj2)
  TYPE(NodeData_), INTENT(INOUT) :: obj1
  !! destination
  TYPE(NodeData_), INTENT(IN) :: obj2
  !! source

  obj1%globalNodeNum = obj2%globalNodeNum
  obj1%localNodeNum = obj2%localNodeNum
  obj1%nodeType = obj2%nodeType
  obj1%nodeCoord = obj2%nodeCoord
  IF (ALLOCATED(obj2%globalNodes)) obj1%globalNodes = obj2%globalNodes
  IF (ALLOCATED(obj2%globalElements)) obj1%globalElements = &
    obj2%globalElements
  IF (ALLOCATED(obj2%extraGlobalNodes)) obj1%extraGlobalNodes = &
    obj2%extraGlobalNodes

END SUBROUTINE NodeData_Copy

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-29
! summary: Displays a single `NodeData_` object
!
! Prints `msg`, then the node numbers, the node type and the
! coordinates.
! It skips each array that the node has not allocated.

SUBROUTINE NodeData_Display(obj, msg, unitno)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! node data
  CHARACTER(*), INTENT(IN) :: msg
  !! message printed before the data
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output

  CALL Display(msg, unitno=unitno)
  CALL Display(obj%globalNodeNum, msg="globalNodeNum: ", unitno=unitno)
  CALL Display(obj%localNodeNum, msg="localNodeNum: ", unitno=unitno)

  SELECT CASE (obj%nodeType)
  CASE (INTERNAL_NODE)
    CALL Display("nodeType: INTERNAL_NODE", unitno=unitno)
  CASE (BOUNDARY_NODE)
    CALL Display("nodeType: BOUNDARY_NODE", unitno=unitno)
  CASE (DOMAIN_BOUNDARY_NODE)
    CALL Display("nodeType: DOMAIN_BOUNDARY_NODE", unitno=unitno)
  CASE (GHOST_NODE)
    CALL Display("nodeType: GHOST_NODE", unitno=unitno)
  END SELECT

  CALL Display(obj%nodeCoord(1), msg="xCoord: ", unitno=unitno)
  CALL Display(obj%nodeCoord(2), msg="yCoord: ", unitno=unitno)
  CALL Display(obj%nodeCoord(3), msg="zCoord: ", unitno=unitno)

! globalNodes
  IF (ALLOCATED(obj%globalNodes)) THEN
    CALL Display(obj%globalNodes, msg="globalNodes: ", unitno=unitno)
  END IF

! extraGlobalNodes
  IF (ALLOCATED(obj%extraGlobalNodes)) THEN
    CALL Display(obj%extraGlobalNodes, msg="extraGlobalNodes: ", &
                 unitno=unitno)
  END IF

! globalElements
  IF (ALLOCATED(obj%globalElements)) THEN
    CALL Display(obj%globalElements, msg="globalElements: ", unitno=unitno)
  END IF
END SUBROUTINE NodeData_Display

!----------------------------------------------------------------------------
!                                                       NodeData_Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Resets a node to its default values
!
! Resets the node numbers, the node type and the coordinates.
! The node type becomes `INTERNAL_NODE`.
! It also deallocates `globalNodes`, `globalElements` and
! `extraGlobalNodes`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)

SUBROUTINE NodeData_Deallocate(obj)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  obj%globalNodeNum = 0
  obj%localNodeNum = 0
  obj%nodeType = INTERNAL_NODE
  obj%nodeCoord = 0.0_DFP
  IF (ALLOCATED(obj%globalNodes)) DEALLOCATE (obj%globalNodes)
  IF (ALLOCATED(obj%globalElements)) DEALLOCATE (obj%globalElements)
  IF (ALLOCATED(obj%extraGlobalNodes)) DEALLOCATE (obj%extraGlobalNodes)
END SUBROUTINE NodeData_Deallocate

!----------------------------------------------------------------------------
!                                                              NodeData_lt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Less-than operator
!
! Returns `.TRUE.` if the global node number of `obj` is smaller than
! that of `obj2`.
! It compares no other data.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `obj` has the smaller number
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_eq]]

FUNCTION NodeData_lt(obj, obj2) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! first node
  TYPE(NodeData_), INTENT(IN) :: obj2
  !! second node
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the global node number of `obj` is smaller
  ans = obj%globalNodeNum .LT. obj2%globalNodeNum
END FUNCTION NodeData_lt

!----------------------------------------------------------------------------
!                                                              NodeData_eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Equality operator
!
! Returns `.TRUE.` if both nodes have the same global node number.
! It compares no other data.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the global node numbers are equal
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_lt]]

FUNCTION NodeData_eq(obj, obj2) RESULT(ans)
  TYPE(NodeData_), INTENT(IN) :: obj
  !! first node
  TYPE(NodeData_), INTENT(IN) :: obj2
  !! second node
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the global node numbers are equal
  ans = obj%globalNodeNum .EQ. obj2%globalNodeNum
END FUNCTION NodeData_eq

!----------------------------------------------------------------------------
!                                                         NodeData_Pointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Returns a pointer to a new `NodeData_`
!
! Allocates a new `NodeData_` object and returns a pointer to it.
! The object has default values.
! The caller must deallocate the pointer.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)

FUNCTION NodeData_Pointer() RESULT(ans)
  CLASS(NodeData_), POINTER :: ans
  !! pointer to the new object
  ALLOCATE (NodeData_ :: ans)
END FUNCTION NodeData_Pointer

!----------------------------------------------------------------------------
!                                                               NodeDataSet
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Sets the data of a node
!
! Sets the data of the node.
! It changes the data whose argument is present and leaves the rest.
! The arrays `globalNodes`, `globalElements` and `extraGlobalNodes`
! replace the old arrays, and they take the size of the new data.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!   sets the node, then copies it
!
! See also: [[NodeData_SetGlobalNodeNum]]

SUBROUTINE NodeData_Set(obj, globalNodeNum, localNodeNum, &
                        nodeType, globalNodes, globalElements, &
                        extraGlobalNodes, nodeCoord)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNodeNum
  !! global node number
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: localNodeNum
  !! local node number
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: nodeType
  !! node type
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNodes(:)
  !! global node numbers around the node
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalElements(:)
  !! global element numbers around the node
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: extraGlobalNodes(:)
  !! extra global node numbers
  REAL(DFP), OPTIONAL, INTENT(IN) :: nodeCoord(3)
  !! node coordinates

  IF (PRESENT(globalNodeNum)) obj%globalNodeNum = globalNodeNum
  IF (PRESENT(localNodeNum)) obj%localNodeNum = localNodeNum
  IF (PRESENT(nodeType)) obj%nodeType = nodeType
  IF (PRESENT(globalNodes)) obj%globalNodes = globalNodes
  IF (PRESENT(globalElements)) obj%globalElements = globalElements
  IF (PRESENT(extraGlobalNodes)) obj%extraGlobalNodes = extraGlobalNodes
  IF (PRESENT(nodeCoord)) obj%nodeCoord = nodeCoord
END SUBROUTINE NodeData_Set

!----------------------------------------------------------------------------
!                                                           SetGlobalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-15
! summary: Sets the global node number
!
! Sets the global node number of the node to `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_Set]], [[NodeData_GetGlobalNodeNum]]

PURE SUBROUTINE NodeData_SetGlobalNodeNum(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! global node number
  obj%globalNodeNum = ans
END SUBROUTINE NodeData_SetGlobalNodeNum

!----------------------------------------------------------------------------
!                                                           SetLocalNodeNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-15
! summary: Sets the local node number
!
! Sets the local node number of the node to `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_Set]], [[NodeData_GetLocalNodeNum]]

PURE SUBROUTINE NodeData_SetLocalNodeNum(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! local node number
  obj%localNodeNum = ans
END SUBROUTINE NodeData_SetLocalNodeNum

!----------------------------------------------------------------------------
!                                                               SetNodeType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the type of the node
!
! Sets the node type of the node to `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_Set]], [[NodeData_GetNodeType]]

PURE SUBROUTINE NodeData_SetNodeType(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! node type
  obj%nodeType = ans
END SUBROUTINE NodeData_SetNodeType

!----------------------------------------------------------------------------
!                                                       SetTotalGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocates the list of global nodes around the node
!
! Allocates `obj%globalNodes` with `ans` entries.
! The entries are not set.
! Use [[NodeData_SetGlobalNodes]] to fill them.
!
! @warning
! Deallocate `obj%globalNodes` before this call.
! @endwarning
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetGlobalNodes]]

PURE SUBROUTINE NodeData_SetTotalGlobalNodes(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! number of global nodes around the node
  ALLOCATE (obj%globalNodes(ans))
END SUBROUTINE NodeData_SetTotalGlobalNodes

!----------------------------------------------------------------------------
!                                                    SetTotalExtraGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocates the list of extra global nodes of the node
!
! Allocates `obj%extraGlobalNodes` with `ans` entries.
! The entries are not set.
! Use [[NodeData_SetExtraGlobalNodes]] to fill them.
!
! @warning
! Deallocate `obj%extraGlobalNodes` before this call.
! @endwarning
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetExtraGlobalNodes]]

PURE SUBROUTINE NodeData_SetTotalExtraGlobalNodes(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! number of extra global nodes
  ALLOCATE (obj%extraGlobalNodes(ans))
END SUBROUTINE NodeData_SetTotalExtraGlobalNodes

!----------------------------------------------------------------------------
!                                                     SetTotalGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocates the list of global elements around the node
!
! Allocates `obj%globalElements` with `ans` entries.
! The entries are not set.
! Use [[NodeData_SetGlobalElements]] to fill them.
!
! @warning
! Deallocate `obj%globalElements` before this call.
! @endwarning
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetGlobalElements]]

PURE SUBROUTINE NodeData_SetTotalGlobalElements(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans
  !! number of global elements around the node
  ALLOCATE (obj%globalElements(ans))
END SUBROUTINE NodeData_SetTotalGlobalElements

!----------------------------------------------------------------------------
!                                                               SetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the coordinates of the node
!
! Sets the coordinates of the node to `ans`.
! A node always holds three coordinates.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Set_test_1.F90)
!
! See also: [[NodeData_Set]], [[NodeData_GetNodeCoord]]

PURE SUBROUTINE NodeData_SetNodeCoord(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  REAL(DFP), INTENT(IN) :: ans(3)
  !! node coordinates (x, y, z)
  obj%nodeCoord = ans
END SUBROUTINE NodeData_SetNodeCoord

!----------------------------------------------------------------------------
!                                                             SetGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the global nodes around the node
!
! Copies the first entries of `ans` into `obj%globalNodes`.
! The number copied is the current size of `obj%globalNodes`.
!
! @note
! Allocate `obj%globalNodes` first with [[NodeData_SetTotalGlobalNodes]].
! `ans` must be at least as long as `obj%globalNodes`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetTotalGlobalNodes]], [[NodeData_Set]]

PURE SUBROUTINE NodeData_SetGlobalNodes(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans(:)
  !! global node numbers around the node

  INTEGER(I4B) :: tsize, ii

  tsize = SIZE(obj%globalNodes)
  DO ii = 1, tsize
    obj%globalNodes(ii) = ans(ii)
  END DO
END SUBROUTINE NodeData_SetGlobalNodes

!----------------------------------------------------------------------------
!                                                        SetExtraGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the extra global nodes of the node
!
! Copies the first entries of `ans` into `obj%extraGlobalNodes`.
! The number copied is the current size of `obj%extraGlobalNodes`.
!
! @note
! Allocate `obj%extraGlobalNodes` first with
! [[NodeData_SetTotalExtraGlobalNodes]].
! `ans` must be at least as long as `obj%extraGlobalNodes`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetTotalExtraGlobalNodes]], [[NodeData_Set]]

PURE SUBROUTINE NodeData_SetExtraGlobalNodes(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans(:)
  !! extra global node numbers

  INTEGER(I4B) :: tsize, ii

  tsize = SIZE(obj%extraGlobalNodes)
  DO ii = 1, tsize
    obj%extraGlobalNodes(ii) = ans(ii)
  END DO
END SUBROUTINE NodeData_SetExtraGlobalNodes

!----------------------------------------------------------------------------
!                                                          SetGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the global elements around the node
!
! Copies the first entries of `ans` into `obj%globalElements`.
! The number copied is the current size of `obj%globalElements`.
!
! @note
! Allocate `obj%globalElements` first with
! [[NodeData_SetTotalGlobalElements]].
! `ans` must be at least as long as `obj%globalElements`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetTotalGlobalElements]], [[NodeData_Set]]

PURE SUBROUTINE NodeData_SetGlobalElements(obj, ans)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: ans(:)
  !! global element numbers around the node

  INTEGER(I4B) :: tsize, ii

  tsize = SIZE(obj%globalElements)
  DO ii = 1, tsize
    obj%globalElements(ii) = ans(ii)
  END DO
END SUBROUTINE NodeData_SetGlobalElements

!----------------------------------------------------------------------------
!                                                                  SetID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Sets the local node number
!
! Sets the local node number of the node to `id`.
! It does the same as [[NodeData_SetLocalNodeNum]].
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_Copy_test_1.F90)
!
! See also: [[NodeData_SetLocalNodeNum]]

SUBROUTINE NodeData_SetID(obj, id)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(IN) :: id
  !! local node number
  obj%localNodeNum = id
END SUBROUTINE NodeData_SetID

!----------------------------------------------------------------------------
!                                                       ExpandGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Appends a global element to the node, growing the list in chunks
!
! Appends `val` to `obj%globalElements`.
! The list grows by `chunk_size` entries when it is full.
! This avoids a reallocation for every added element.
!
! Call it once for each element to add.
! Then call it once with `finished` set to `.TRUE.`.
! That call shrinks the list to its true length `n`.
!
! If `obj%globalElements` is not allocated, the first call allocates it.
! If `finished` is `.TRUE.` and you added no value, the list gets size 0.
!
! @note
! Set `n` to 0 before the first call.
! Later calls update `n`, so do not change it between calls.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_ExpandGlobalElements_test_1.F90)
!
! See also: [[NodeData_ExpandGlobalNodes]],
! [[NodeData_GetPointerToGlobalElements]]

PURE SUBROUTINE NodeData_ExpandGlobalElements(obj, n, chunk_size, val, &
                                              finished)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: n
  !! number of values added so far; `0` before the first call
  INTEGER(I4B), INTENT(IN) :: chunk_size
  !! number of entries added when the list is full; values below 1 act as 1
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: val
  !! global element number to append
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
  !! if `.TRUE.`, the list shrinks to the size `n`

  CALL Expand(vec=obj%globalElements, n=n, chunk_size=chunk_size, &
              val=val, finished=finished)

END SUBROUTINE NodeData_ExpandGlobalElements

!----------------------------------------------------------------------------
!                                                           ExpandGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Appends a global node to the node, growing the list in chunks
!
! Appends `val` to `obj%globalNodes`.
! The list grows by `chunk_size` entries when it is full.
! This avoids a reallocation for every added node.
!
! Call it once for each node to add.
! Then call it once with `finished` set to `.TRUE.`.
! That call shrinks the list to its true length `n`.
!
! If `obj%globalNodes` is not allocated, the first call allocates it.
! If `finished` is `.TRUE.` and you added no value, the list gets size 0.
!
! @note
! Set `n` to 0 before the first call.
! Later calls update `n`, so do not change it between calls.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_ExpandGlobalElements_test_1.F90)
!
! See also: [[NodeData_ExpandGlobalElements]]

PURE SUBROUTINE NodeData_ExpandGlobalNodes(obj, n, chunk_size, val, &
                                           finished)
  TYPE(NodeData_), INTENT(INOUT) :: obj
  !! node data
  INTEGER(I4B), INTENT(INOUT) :: n
  !! number of values added so far; `0` before the first call
  INTEGER(I4B), INTENT(IN) :: chunk_size
  !! number of entries added when the list is full; values below 1 act as 1
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: val
  !! global node number to append
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
  !! if `.TRUE.`, the list shrinks to the size `n`

  CALL Expand(vec=obj%globalNodes, n=n, chunk_size=chunk_size, &
              val=val, finished=finished)

END SUBROUTINE NodeData_ExpandGlobalNodes

!----------------------------------------------------------------------------
!                                                GetPointerToGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a pointer to the global elements around the node
!
! Returns a pointer to `obj%globalElements`.
! It does not copy the data.
!
! @warning
! Allocate `obj%globalElements` before calling it.
! The pointer stays valid while `obj` exists and the list keeps its size.
! @endwarning
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/NodeData_ExpandGlobalElements_test_1.F90)
!
! See also: [[NodeData_GetGlobalElements]]

FUNCTION NodeData_GetPointerToGlobalElements(obj) RESULT(ans)
  TYPE(NodeData_), TARGET, INTENT(IN) :: obj
  !! node data
  INTEGER(I4B), POINTER :: ans(:)
  !! pointer to the global element numbers around the node
  ans => obj%globalElements
END FUNCTION NodeData_GetPointerToGlobalElements

END MODULE NodeData_Class
