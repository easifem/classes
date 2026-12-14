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

! make sure to define following methods for TreeData_
! Display
! eq
! lt
!
! Note: eq function is always called first
! Note: lt function is  called only after calling eq
! When you insert data, make sure the data is a valid target
!
! SUBROUTINE obj_Display(obj, msg, unitno)
!   CLASS(IntTreeData_), INTENT(IN) :: obj
!   CHARACTER(*), INTENT(IN) :: msg
!   INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
! END SUBROUTINE obj_Display
!
! FUNCTION obj_lt(obj, obj2) RESULT(ans)
!   CLASS(IntTreeData_), INTENT(IN) :: obj
!   CLASS(IntTreeData_), INTENT(IN) :: obj2
!   LOGICAL(LGT) :: ans
! END FUNCTION obj_lt
!
! FUNCTION obj_eq(obj, obj2) RESULT(ans)
!   CLASS(IntTreeData_), INTENT(IN) :: obj
!   CLASS(IntTreeData_), INTENT(IN) :: obj2
!   LOGICAL(LGT) :: ans
! END FUNCTION obj_eq

! if you want to update the id then you sould define
! Binary_Tree_Activate_SetID_Method
! In this case TreeData_ should define TreeData_SetID method
! In this case SetID method is available in BinaryTree

#if !defined(Binary_Tree_Type_Name)
#error Binary_Tree_Type_Name must be defined
#endif

! The including module imports TreeData_ and its methods, e.g.
! USE IntTreeData_Class, ONLY: TreeData_ => IntTreeData_
USE Display_Method, ONLY: BlankLines
USE Display_Method, ONLY: Display
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Binary_Tree_Type_Name

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "BinaryTree.inc"
#endif

TYPE TreeNode_
  TYPE(TreeNode_), POINTER :: left => NULL()
  !! child that holds the smaller values
  TYPE(TreeNode_), POINTER :: right => NULL()
  !! child that holds the larger values
  TYPE(TreeNode_), POINTER :: parent => NULL()
  !! parent node, null at the root
  TYPE(TreeData_), POINTER :: VALUE => NULL()
  !! value of the node; the caller owns it
END TYPE TreeNode_

!----------------------------------------------------------------------------
!                                                      Binary_Tree_Type_Name
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Binary search tree of `TreeData_` values
!
! The type name comes from the macro `Binary_Tree_Type_Name`.
! The value type comes from `TreeData_`.
! `TreeData_` must provide the comparisons `lt` and `eq`.
!
! An object holds a pointer to a node, called the sentinel, and the
! number of values in the tree.
! The sentinel is the root of the tree.
! A subtree returned by `GetNode` is also an object of this type.

TYPE Binary_Tree_Type_Name
  PRIVATE
  INTEGER :: tsize = 0
  !! number of values in the tree
  TYPE(TreeNode_), POINTER :: sentinel => NULL()
  !! root node of the tree
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: ASSOCIATED => obj_ASSOCIATED
  !! Returns true if sentinel is ASSOCIATED

  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate an empty tree
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate a tree with new nodes for the values of another tree
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2
  !! Initiate the tree

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Free all nodes; the values are kept
  PROCEDURE, PUBLIC, PASS(obj) :: Unlink => obj_Unlink
  !! Detach the object from its nodes without touching them
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Return the stored number of values
  PROCEDURE, PASS(obj) :: SetSize => obj_SetSize
  !! Count the values below the sentinel and store the count

  PROCEDURE, PASS(obj) :: Insert_1 => obj_Insert_1
  !! Insert each value of another tree into the tree
  PROCEDURE, PASS(obj) :: Insert_2 => obj_Insert_2
  !! Insert a pointer to a value
  GENERIC, PUBLIC :: Insert => Insert_1, Insert_2
  !! Insert a value or a tree

  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the size and the values in sorted order

  PROCEDURE, PASS(obj) :: GetNode1 => obj_GetNode_1
  !! Get the subtree whose root holds a given value
  PROCEDURE, PASS(obj) :: GetNode2 => obj_GetNode_2
  !! Get the parent, left or right subtree, or the sentinel itself
  GENERIC, PUBLIC :: GetNode => GetNode1, GetNode2
  !! Get a subtree that shares its nodes with the tree

  PROCEDURE, PASS(obj) :: GetValuePointer1 => obj_GetValuePointer_1
  !! Get a pointer to the stored value equal to a given value
  PROCEDURE, PASS(obj) :: GetValuePointer2 => obj_GetValuePointer_2
  !! Get a pointer to the value stored at the sentinel
  GENERIC, PUBLIC :: GetValuePointer => GetValuePointer1,  &
    & GetValuePointer2
  !! Get a pointer to a stored value

  PROCEDURE, PUBLIC, PASS(obj) :: GetMax => obj_GetMax
  !! Get the subtree of the largest value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxPointer => obj_GetMaxPointer
  !! Get a pointer to the largest value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMin => obj_GetMin
  !! Get the subtree of the smallest value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinPointer => obj_GetMinPointer
  !! Get a pointer to the smallest value
  PROCEDURE, PUBLIC, PASS(obj) :: GetSuccessor => obj_GetSuccessor
  !! Get the subtree of the next larger value
  PROCEDURE, PUBLIC, PASS(obj) :: GetPredecessor => obj_GetPredecessor
  !! Get the subtree of the next smaller value
  PROCEDURE, PASS(obj) :: Remove_1 => obj_Remove_1
  !! Remove the node held by a subtree
  PROCEDURE, PASS(obj) :: Remove_2 => obj_Remove_2
  !! Remove a value
  GENERIC, PUBLIC :: Remove => Remove_1, Remove_2
  !! Remove a node or a value
#ifdef Binary_Tree_Activate_SetID_Method
  PROCEDURE, PUBLIC, PASS(obj) :: SetID => obj_SetID
  !! Number the values in sorted order
  !! This binding exists only when `Binary_Tree_Activate_SetID_Method`
  !! is defined. Then `TreeData_SetID` is called for each value.
#endif

END TYPE Binary_Tree_Type_Name

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!                                                             ASSOCIATED
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary:  Returns true if the tree has a sentinel node
!
! The sentinel is the root node of the tree.
! It exists after `Initiate` and is gone after `Unlink`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the sentinel exists
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/ASSOCIATED_test_1.F90)

FUNCTION obj_ASSOCIATED(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  LOGICAL(LGT) :: ans
  !! true if the sentinel exists

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_ASSOCIATED()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = ASSOCIATED(obj%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_ASSOCIATED

!----------------------------------------------------------------------------
!                                                               Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Initiates an empty tree
!
! This frees the old nodes of `obj`, if any, and sets the size to
! zero. It then creates a new sentinel node.
! The tree holds no values afterwards.
!
! @warning
! Do not call it on a tree from `GetNode`, `GetMin`, `GetMax`,
! `GetSuccessor` or `GetPredecessor`: it would free nodes of the
! source tree. Call `Unlink` on such a tree first.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]]

SUBROUTINE obj_Initiate1(obj)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! Tree to be initiated

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! free the old nodes and reset the size
  CALL obj%DEALLOCATE()
  ALLOCATE (obj%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Initiate1

!----------------------------------------------------------------------------
!                                                               Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-22
! summary:  Initiates a tree from another tree
!
! This creates an empty tree in `obj`. It then inserts each value of
! `other` into `obj`, so `obj` gets new nodes of the same shape.
! The nodes are copied. The values are not copied: both trees point
! to the same values.
! Afterwards a change of the nodes of one tree, by `Insert`, `Remove`
! or `DEALLOCATE`, does not change the other tree.
! If `other` has no sentinel or no values, `obj` is an empty tree.
!
! @note
! `obj` and `other` must be different trees.
! @endnote
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Insert_1]]

SUBROUTINE obj_Initiate2(obj, other)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree to initiate
  TYPE(Binary_Tree_Type_Name), INTENT(INOUT) :: other
  !! the tree whose values are inserted into `obj`

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL obj%Initiate()
  CALL TreeNodeInsertValues(obj, other%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Initiate2

!----------------------------------------------------------------------------
!                                                       TreeNodeInsertValues
!----------------------------------------------------------------------------

! Insert the values below node into obj in preorder.
! Preorder keeps the shape of the source tree.

RECURSIVE SUBROUTINE TreeNodeInsertValues(obj, node)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree that receives the values
  TYPE(TreeNode_), POINTER, INTENT(IN) :: node
  !! root of the subtree whose values are inserted

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeInsertValues()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (.NOT. ASSOCIATED(node)) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (ASSOCIATED(node%VALUE)) CALL obj%Insert(node%VALUE)
  CALL TreeNodeInsertValues(obj, node%left)
  CALL TreeNodeInsertValues(obj, node%right)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeInsertValues

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Detaches the tree from its nodes
!
! This sets the size to zero and drops the sentinel.
! It does not touch the nodes or the values.
! Other trees that share the nodes stay valid.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Unlink_test_1.F90)
!
! See also: [[obj_Deallocate]]

SUBROUTINE obj_Unlink(obj)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree to detach

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Unlink()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%tsize = 0
  obj%sentinel => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Unlink

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Frees all nodes of the tree
!
! This sets the size to zero and frees every node of the tree.
! Afterwards the tree has no sentinel node.
! Call `Initiate` before you insert values again.
!
! @note
! The values are not deallocated. The caller owns them.
! @endnote
!
! @warning
! Call it only on the tree that owns the nodes. Do not call it on a
! tree from `GetNode`, `GetMin`, `GetMax`, `GetSuccessor` or
! `GetPredecessor`; call `Unlink` on those instead.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Deallocate_test_1.F90)
! - [test 2](|classes|BinaryTree/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Unlink]]

SUBROUTINE obj_Deallocate(obj)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree to clear

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%tsize = 0
  CALL TreeNodeDeallocate(obj%sentinel)
  obj%sentinel => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Deallocate

!----------------------------------------------------------------------------
!                                                         TreeNodeDeallocate
!----------------------------------------------------------------------------

! Free obj and all nodes below it; the values are kept.

RECURSIVE SUBROUTINE TreeNodeDeallocate(obj)
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: obj
  !! root of the subtree to free; null on return

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeDeallocate()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (.NOT. ASSOCIATED(obj)) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (ASSOCIATED(obj%left)) CALL TreeNodeDeallocate(obj%left)
  IF (ASSOCIATED(obj%right)) CALL TreeNodeDeallocate(obj%right)

  ! The value belongs to the caller, so only the link is dropped.
  obj%VALUE => NULL()
  obj%parent => NULL()
  DEALLOCATE (obj)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeDeallocate

!----------------------------------------------------------------------------
!                                                                  Size
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Returns the number of values in the tree
!
! This returns the stored size. It does not walk the tree.
!
! Returns:
!   ans : INTEGER(I4B) - number of values
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Size_test_1.F90)
!
! See also: [[obj_SetSize]]

FUNCTION obj_Size(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  INTEGER(I4B) :: ans
  !! number of values

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Size()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = obj%tsize

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_Size

!----------------------------------------------------------------------------
!                                                                  SetSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Recomputes the stored size of the tree
!
! This counts the values below the sentinel and stores the count.
! Use it after you point the sentinel at another node.
!
! See also: [[obj_Size]]

SUBROUTINE obj_SetSize(obj)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSize()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%tsize = TreeNodeSize(obj%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_SetSize

!----------------------------------------------------------------------------
!                                                               TreeNodeSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Return the size of the tree

RECURSIVE FUNCTION TreeNodeSize(obj) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the subtree to count
  INTEGER(I4B) :: ans
  !! number of values in the subtree

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeSize()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = 0
  IF (ASSOCIATED(obj)) THEN
    IF (ASSOCIATED(obj%left)) ans = ans + TreeNodeSize(obj%left)
    IF (ASSOCIATED(obj%VALUE)) ans = ans + 1
    IF (ASSOCIATED(obj%right)) ans = ans + TreeNodeSize(obj%right)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeSize

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Displays the size and the values of the tree
!
! This prints `msg`, then the size, then each value in sorted order.
! Each value is printed by the `Display` method of the data type.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Display_test_1.F90)

SUBROUTINE obj_Display(obj, msg, unitno)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  CHARACTER(*), INTENT(IN) :: msg
  !! title printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Display()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL Display(msg, unitno=unitno)
  CALL Display(obj%tsize, "tsize: ", unitno=unitno)
  CALL Display("Tree Data:", unitno=unitno)
  CALL BlankLines(nol=1, unitno=unitno)
  CALL TreeNodeDisplay(obj%sentinel, msg="node%root:", unitno=unitno)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Display

!----------------------------------------------------------------------------
!                                                           TreeNodeDisplay
!----------------------------------------------------------------------------

! Display the values below obj in sorted order.

RECURSIVE SUBROUTINE TreeNodeDisplay(obj, msg, unitno)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the subtree to display
  CHARACTER(*), INTENT(IN) :: msg
  !! message printed with the value of obj
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeDisplay()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (ASSOCIATED(obj)) THEN
    IF (ASSOCIATED(obj%left)) THEN
      CALL TreeNodeDisplay(obj=obj%left, msg="node%left:", unitno=unitno)
    END IF

    IF (ASSOCIATED(obj%VALUE)) THEN
      CALL TreeData_Display(obj%VALUE, msg, unitno=unitno)
      CALL BlankLines(nol=1, unitno=unitno)
    END IF

    IF (ASSOCIATED(obj%right)) THEN
      CALL TreeNodeDisplay(obj=obj%right, msg="node%right:", &
                           unitno=unitno)
    END IF
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeDisplay

!----------------------------------------------------------------------------
!                                                                Insert
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Inserts the values of another tree into the tree
!
! This inserts each value of `z` into `obj`, one by one, at its own
! sorted place. Each value gets a new node in `obj`.
! The order comes from the `lt` and `eq` methods of the data type.
! A value equal to one already in `obj` is not inserted.
! If `obj` or `z` has no sentinel, nothing happens.
! If `z` holds no value, nothing happens.
!
! The nodes are copied. The values are not copied: both trees point
! to the same values. `z` is not changed. Free its nodes as usual:
! `DEALLOCATE` if `z` owns them, `Unlink` if it is a subtree from
! `GetNode`.
!
! Examples
!
! - [test 2](|classes|BinaryTree/examples/Insert_test_2.F90)
! - [test 3](|classes|BinaryTree/examples/Insert_test_3.F90)
! - [test 4](|classes|BinaryTree/examples/Insert_test_4.F90)
!
! See also: [[obj_Insert_2]]

SUBROUTINE obj_Insert_1(obj, z)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree that receives the values
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: z
  !! the tree whose values are inserted

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Insert_1()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (ASSOCIATED(obj%sentinel)) CALL TreeNodeInsertValues(obj, z%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Insert_1

!----------------------------------------------------------------------------
!                                                            TreeNodeInsert
!----------------------------------------------------------------------------

! Link the single node z into the tree whose root is obj.
! If obj holds no value, z becomes the root.

SUBROUTINE TreeNodeInsert(obj, z, tsize)
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: obj
  !! root of the tree
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: z
  !! the new node, with a value and no children
  INTEGER(I4B), INTENT(INOUT) :: tsize
  !! 1 if z is linked, 0 if an equal value exists

  ! internal variables
  TYPE(TreeNode_), POINTER :: x, y
  LOGICAL(LGT) :: is_nil
  TYPE(TreeData_), POINTER :: key1, key2

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeInsert()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  tsize = 1

  is_nil = .NOT. ASSOCIATED(obj%VALUE)
  IF (is_nil) THEN
    ! free the empty sentinel before z takes its place
    DEALLOCATE (obj)
    obj => z
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  y => obj

  key1 => z%VALUE
  key2 => obj%VALUE

  IF (TreeData_eq(key1, key2)) THEN
    NULLIFY (x, y)
    tsize = 0
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (TreeData_lt(key1, key2)) THEN
    x => obj%left
  ELSE
    x => obj%right
  END IF

  DO

    is_nil = .NOT. ASSOCIATED(x)
    IF (is_nil) EXIT

    y => x
    key1 => z%VALUE
    key2 => x%VALUE

    IF (TreeData_eq(key1, key2)) THEN
      NULLIFY (x, y)
      tsize = 0
#ifdef DEBUG_VER
      CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                              '[END] ')
#endif
      RETURN
    END IF

    IF (TreeData_lt(key1, key2)) THEN
      x => x%left
    ELSE
      x => x%right
    END IF

  END DO

  ! The value of y differs from the value of z: the loop checked it.
  z%parent => y
  key1 => z%VALUE
  key2 => y%VALUE

  IF (TreeData_lt(key1, key2)) THEN
    y%left => z

  ELSE
    y%right => z

  END IF

  x => NULL()
  y => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeInsert

!----------------------------------------------------------------------------
!                                                                Insert
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Inserts a value into the tree
!
! This makes a new node that points to `VALUE` and inserts it.
! If an equal value already exists, nothing is inserted and the new
! node is freed.
! If `obj` has no sentinel, or `VALUE` is not associated, nothing
! happens.
!
! `VALUE` is a pointer dummy. Pass a pointer, or a variable with the
! `TARGET` attribute. A temporary, such as a structure constructor or
! an expression, is rejected by the compiler.
!
! @warning
! The tree keeps a pointer to `VALUE`. It does not copy it. Keep
! `VALUE` alive as long as the tree uses it.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Insert_test_1.F90)
! - [test 5](|classes|BinaryTree/examples/Insert_test_5.F90)
!
! See also: [[obj_Insert_1]]

SUBROUTINE obj_Insert_2(obj, VALUE)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree that receives the value
  TYPE(TreeData_), POINTER, INTENT(IN) :: VALUE
  !! the value to insert; the tree keeps this pointer

  ! internal variables
  TYPE(TreeNode_), POINTER :: newNode
  INTEGER(I4B) :: tsize
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Insert_2()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = ASSOCIATED(obj%sentinel)
  IF (isok) isok = ASSOCIATED(VALUE)

  IF (isok) THEN
    ALLOCATE (newNode)
    newNode%VALUE => VALUE
    CALL TreeNodeInsert(obj%sentinel, newNode, tsize)
    obj%tsize = obj%tsize + tsize

    ! An equal value exists, so the new node is not linked: free it.
    IF (tsize .EQ. 0) DEALLOCATE (newNode)
    newNode => NULL()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Insert_2

!----------------------------------------------------------------------------
!                                                             GetNode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Get node by specifying the value
!
! This searches `obj` for a node that holds a value equal to `VALUE`.
! It returns that node, with all its children, as a tree.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If no node matches, or `obj` has no sentinel node, the returned tree
! has no sentinel node. This routine allocates nothing.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetNode_test_1.F90)
! - [test 2](|classes|BinaryTree/examples/GetNode_test_2.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetNode_2]]

FUNCTION obj_GetNode_1(obj, VALUE) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree to search
  TYPE(TreeData_), INTENT(IN) :: VALUE
  !! the value to look for
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the matching node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNode_1()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    ans%sentinel => TreeNodeGetNodePointer(obj%sentinel, VALUE)
    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetNode_1

!----------------------------------------------------------------------------
!                                                             GetNode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Get node stored at the sentinel level
!
! This returns the sentinel node of `obj`, or a node next to it, as a
! tree. Use `opt` to choose the node.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If `opt` is not one of the listed values, or `obj` has no sentinel
! node, the returned tree has no sentinel node.
! This routine allocates nothing.
! The size of the returned tree is the number of values in the
! subtree below the selected node.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 2](|classes|BinaryTree/examples/GetNode_test_2.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetNode_1]]

FUNCTION obj_GetNode_2(obj, opt) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  INTEGER(I4B), INTENT(IN) :: opt
  !! selects the node:
  !! -2 for parent
  !! -1 for left
  !! 0 for sentinel
  !! 1 for right
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the selected node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNode_2()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()

  IF (ASSOCIATED(obj%sentinel)) THEN
    SELECT CASE (opt)
    CASE (-2)
      ans%sentinel => obj%sentinel%parent
    CASE (-1)
      ans%sentinel => obj%sentinel%left
    CASE (0)
      ans%sentinel => obj%sentinel
    CASE (1)
      ans%sentinel => obj%sentinel%right
    END SELECT

    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetNode_2

!----------------------------------------------------------------------------
!                                                             GetValuePointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Get the pointer to the value by specifying the key
!
! This searches `obj` for a value equal to `VALUE`.
! It returns a pointer to the stored value, not to a copy.
! If no value matches, or `obj` has no sentinel node, the pointer is
! null.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetValuePointer_test_1.F90)
!
! See also: [[obj_GetValuePointer_2]]

FUNCTION obj_GetValuePointer_1(obj, VALUE) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree to search
  TYPE(TreeData_), INTENT(IN) :: VALUE
  !! the value to look for
  TYPE(TreeData_), POINTER :: ans
  !! pointer to the stored value, or null if there is none

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetValuePointer_1()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()
  IF (ASSOCIATED(obj%sentinel)) &
    ans => TreeNodeGetValuePointer(obj%sentinel, VALUE)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetValuePointer_1

!----------------------------------------------------------------------------
!                                                             GetValuePointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-23
! summary:  Get the pointer to the value stored at the node level
!
! This returns a pointer to the value held by the sentinel node of
! `obj`. The pointer is null if `obj` has no sentinel node or the
! node holds no value.
!
! Examples
!
! - [test 2](|classes|BinaryTree/examples/GetValuePointer_test_2.F90)
!
! See also: [[obj_GetValuePointer_1]]

FUNCTION obj_GetValuePointer_2(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  TYPE(TreeData_), POINTER :: ans
  !! pointer to the value of the sentinel node, or null

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetValuePointer_2()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()
  IF (ASSOCIATED(obj%sentinel)) ans => obj%sentinel%VALUE

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetValuePointer_2

!----------------------------------------------------------------------------
!                                                   TreeNodeGetValuePointer
!----------------------------------------------------------------------------

! Return a pointer to the stored value equal to VALUE, or null.

FUNCTION TreeNodeGetValuePointer(obj, VALUE) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the tree to search
  TYPE(TreeData_), INTENT(IN) :: VALUE
  !! the value to look for
  TYPE(TreeData_), POINTER :: ans
  !! pointer to the stored value, or null

  ! internal variable
  TYPE(TreeNode_), POINTER :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetValuePointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()
  node => TreeNodeGetNodePointer(obj, VALUE)
  IF (ASSOCIATED(node)) ans => node%VALUE
  NULLIFY (node)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetValuePointer

!----------------------------------------------------------------------------
!                                                    TreeNodeGetNodePointer
!----------------------------------------------------------------------------

! Return the node whose value equals VALUE, or null.

FUNCTION TreeNodeGetNodePointer(obj, VALUE) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the tree to search
  TYPE(TreeData_), INTENT(IN) :: VALUE
  !! the value to look for
  TYPE(TreeNode_), POINTER :: ans
  !! the matching node, or null

  ! internal variable
  LOGICAL(LGT) :: isok, is_nil

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetNodePointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()

  is_nil = .NOT. ASSOCIATED(obj%VALUE)
  IF (is_nil) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  isok = TreeData_eq(VALUE, obj%VALUE)
  IF (isok) THEN
    ans => obj
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (TreeData_lt(VALUE, obj%VALUE)) THEN
    ans => obj%left
  ELSE
    ans => obj%right
  END IF

  DO

    isok = ASSOCIATED(ans)
    IF (.NOT. isok) EXIT

    isok = TreeData_eq(VALUE, ans%VALUE)
    IF (isok) EXIT

    IF (TreeData_lt(VALUE, ans%VALUE)) THEN
      ans => ans%left

    ELSE
      ans => ans%right

    END IF

  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetNodePointer

!----------------------------------------------------------------------------
!                                                                    GetMin
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node that holds the smallest value
!
! This follows the left links from the sentinel node of `obj` down to
! the last node. It returns that node, with its children, as a tree.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If `obj` has no sentinel node, the returned tree has none either.
! This routine allocates nothing.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetMin_test_1.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetMinPointer]], [[obj_GetMax]]

FUNCTION obj_GetMin(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the node of the smallest value

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMin()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    ans%sentinel => TreeNodeGetMinPointer(obj%sentinel)
    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetMin

!----------------------------------------------------------------------------
!                                                             GetMinPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the pointer to the smallest value
!
! This follows the left links from the sentinel node of `obj` down to
! the last node. It returns a pointer to the value of that node.
! The pointer is null if `obj` has no sentinel node or holds no value.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetMin_test_1.F90)
!
! See also: [[obj_GetMin]], [[obj_GetMaxPointer]]

FUNCTION obj_GetMinPointer(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  TYPE(TreeData_), POINTER :: ans
  !! pointer to the smallest value, or null

  ! internal variable
  TYPE(TreeNode_), POINTER :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMinPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    node => TreeNodeGetMinPointer(obj%sentinel)
    ans => node%VALUE
    node => NULL()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetMinPointer

!----------------------------------------------------------------------------
!                                                     TreeNodeGetMinPointer
!----------------------------------------------------------------------------

! Return the leftmost node below obj; obj must be associated.

FUNCTION TreeNodeGetMinPointer(obj) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the subtree
  TYPE(TreeNode_), POINTER :: ans
  !! node of the smallest value in the subtree

  ! Internal variables
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetMinPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => obj
  DO
    isok = ASSOCIATED(ans%left)
    IF (.NOT. isok) EXIT
    ans => ans%left
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetMinPointer

!----------------------------------------------------------------------------
!                                                                    GetMin
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node that holds the largest value
!
! This follows the right links from the sentinel node of `obj` down to
! the last node. It returns that node, with its children, as a tree.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If `obj` has no sentinel node, the returned tree has none either.
! This routine allocates nothing.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetMax_test_1.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetMaxPointer]], [[obj_GetMin]]

FUNCTION obj_GetMax(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the node of the largest value

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMax()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    ans%sentinel => TreeNodeGetMaxPointer(obj%sentinel)
    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetMax

!----------------------------------------------------------------------------
!                                                             GetMaxPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the pointer to the largest value
!
! This follows the right links from the sentinel node of `obj` down to
! the last node. It returns a pointer to the value of that node.
! The pointer is null if `obj` has no sentinel node or holds no value.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetMax_test_1.F90)
!
! See also: [[obj_GetMax]], [[obj_GetMinPointer]]

FUNCTION obj_GetMaxPointer(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree
  TYPE(TreeData_), POINTER :: ans
  !! pointer to the largest value, or null

  ! internal variable
  TYPE(TreeNode_), POINTER :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMaxPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    node => TreeNodeGetMaxPointer(obj%sentinel)
    ans => node%VALUE
    node => NULL()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetMaxPointer

!----------------------------------------------------------------------------
!                                                     TreeNodeGetMaxPointer
!----------------------------------------------------------------------------

! Return the rightmost node below obj; obj must be associated.

FUNCTION TreeNodeGetMaxPointer(obj) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! root of the subtree
  TYPE(TreeNode_), POINTER :: ans
  !! node of the largest value in the subtree

  ! Internal variables
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetMaxPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans => obj
  DO
    isok = ASSOCIATED(ans%right)
    IF (.NOT. isok) EXIT
    ans => ans%right
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetMaxPointer

!----------------------------------------------------------------------------
!                                                              GetSuccessor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node that follows the sentinel node in sorted order
!
! This returns the successor of the sentinel node of `obj` as a tree.
! The successor holds the next larger value.
!
! 1. If the node has a right child, the successor is the smallest node
!    of the right subtree.
! 2. Otherwise, the successor is the nearest ancestor that has the node
!    in its left subtree.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If `obj` has no sentinel node, the returned tree has none either.
! If the node holds the largest value, the returned tree has no
! sentinel node. This routine allocates nothing.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetSuccessor_test_1.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetPredecessor]]

FUNCTION obj_GetSuccessor(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree, its sentinel node is the starting node
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the successor node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetSuccessor()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    ans%sentinel => TreeNodeGetSuccessorPointer(obj%sentinel)
    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetSuccessor

!----------------------------------------------------------------------------
!                                               TreeNodeGetSuccessorPointer
!----------------------------------------------------------------------------

! Return the node of the next larger value, or null.

FUNCTION TreeNodeGetSuccessorPointer(obj) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! the starting node; must be associated
  TYPE(TreeNode_), POINTER :: ans
  !! the successor node, or null if obj holds the largest value

  ! internal varibles
  LOGICAL(LGT) :: isok
  TYPE(TreeNode_), POINTER :: x

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetSuccessorPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = ASSOCIATED(obj%right)

  IF (isok) THEN
    ans => TreeNodeGetMinPointer(obj%right)
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  x => obj
  ans => x%parent

  DO
    isok = ASSOCIATED(ans)
    IF (.NOT. isok) EXIT

    isok = .NOT. ASSOCIATED(x, ans%right)
    IF (isok) EXIT

    x => ans
    ans => ans%parent

  END DO

  x => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetSuccessorPointer

!----------------------------------------------------------------------------
!                                                             GetPredecessor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the node that precedes the sentinel node in sorted order
!
! This returns the predecessor of the sentinel node of `obj` as a tree.
! The predecessor holds the next smaller value.
!
! 1. If the node has a left child, the predecessor is the largest node
!    of the left subtree.
! 2. Otherwise, the predecessor is the nearest ancestor that has the
!    node in its right subtree.
!
! The returned tree shares its nodes with `obj`. It does not copy them.
! If `obj` has no sentinel node, the returned tree has none either.
! If the node holds the smallest value, the returned tree has no
! sentinel node. This routine allocates nothing.
!
! @warning
! Do not call `DEALLOCATE` on the returned tree. Call `Unlink`
! instead, so that the nodes of `obj` stay valid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/GetPredecessor_test_1.F90)
! - [test 3](|classes|BinaryTree/examples/GetNode_test_3.F90)
!
! See also: [[obj_GetSuccessor]]

FUNCTION obj_GetPredecessor(obj) RESULT(ans)
  CLASS(Binary_Tree_Type_Name), INTENT(IN) :: obj
  !! the tree, its sentinel node is the starting node
  TYPE(Binary_Tree_Type_Name) :: ans
  !! the tree that starts at the predecessor node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetPredecessor()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans%sentinel => NULL()
  IF (ASSOCIATED(obj%sentinel)) THEN
    ans%sentinel => TreeNodeGetPredecessorPointer(obj%sentinel)
    CALL ans%SetSize()
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION obj_GetPredecessor

!----------------------------------------------------------------------------
!                                             TreeNodeGetPredecessorPointer
!----------------------------------------------------------------------------

! Return the node of the next smaller value, or null.

FUNCTION TreeNodeGetPredecessorPointer(obj) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: obj
  !! the starting node; must be associated
  TYPE(TreeNode_), POINTER :: ans
  !! the predecessor node, or null if obj holds the smallest value

  ! internal varibles
  LOGICAL(LGT) :: isok
  TYPE(TreeNode_), POINTER :: x

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeGetPredecessorPointer()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = ASSOCIATED(obj%left)

  IF (isok) THEN
    ans => TreeNodeGetMaxPointer(obj%left)
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  x => obj
  ans => x%parent

  DO
    isok = ASSOCIATED(ans)
    IF (.NOT. isok) EXIT

    isok = .NOT. ASSOCIATED(x, ans%left)
    IF (isok) EXIT

    x => ans
    ans => ans%parent

  END DO

  x => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION TreeNodeGetPredecessorPointer

!----------------------------------------------------------------------------
!                                                           Transplant
!----------------------------------------------------------------------------

! Put the subtree v in the place of the subtree u.

SUBROUTINE TreeNodeTransplant(obj, u, v)
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: obj
  !! root of the tree; changes if u is the root
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: u
  !! the node to replace
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: v
  !! the node that takes the place of u; may be null

  ! internal variables
  LOGICAL(LGT) :: case1, case2

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeTransplant()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  case1 = .NOT. ASSOCIATED(u%parent)

  IF (case1) THEN
    obj => v

  ELSE

    case2 = ASSOCIATED(u%parent%left, u)

    IF (case2) THEN
      u%parent%left => v

    ELSE
      u%parent%right => v
    END IF

  END IF

  IF (ASSOCIATED(v)) v%parent => u%parent

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeTransplant

!----------------------------------------------------------------------------
!                                                                   Remove
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Removes the node held by a subtree from the tree
!
! This routine takes the node of `z` out of `obj`.
! The size of `obj` decreases by one.
! It does nothing if `obj` or `z` is empty.
! If the last node is removed, `obj` gets a new empty sentinel node.
! The tree stays usable, so later calls to `Insert` work.
!
! The removed node is freed, and `z` has no sentinel afterwards.
! The value of the node is kept; the caller owns it.
!
! The node of `z` must belong to `obj`: get `z` from `obj%GetNode`,
! `GetMin`, `GetMax`, `GetSuccessor` or `GetPredecessor`.
! In a debug build a `z` from another tree raises an error, and
! nothing is removed.
!
! @warning
! Other trees that point to the removed node, such as copies of `z`,
! are no longer valid after this call. Do not use them.
! @endwarning
!
! @note
! Calling `z%Unlink()` afterwards is harmless but not needed.
! @endnote
!
! Call it as the generic `obj%Remove(z)`.
!
! Examples
!
! - [test 2](|classes|BinaryTree/examples/Remove_test_2.F90)
! - [test 3](|classes|BinaryTree/examples/Remove_test_3.F90)
! - [test 4](|classes|BinaryTree/examples/Remove_test_4.F90)
!
! See also: [[obj_Remove_2]]

SUBROUTINE obj_Remove_1(obj, z)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree
  TYPE(Binary_Tree_Type_Name), INTENT(INOUT) :: z
  !! the node to remove, usually from `GetNode`

  ! internal variable
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Remove_1()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = ASSOCIATED(obj%sentinel)
  IF (isok) isok = ASSOCIATED(z%sentinel)
  IF (isok) isok = ASSOCIATED(z%sentinel%VALUE)

#ifdef DEBUG_VER
  IF (isok) THEN
    isok = TreeNodeIsBelow(z%sentinel, obj%sentinel)
    IF (.NOT. isok) &
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[ARG ERROR] :: the node of z is not in obj')
  END IF
#endif

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL TreeNodeRemove(obj%sentinel, z%sentinel)
  obj%tsize = obj%tsize - 1

  ! The node is no longer linked into obj: free it. The value
  ! belongs to the caller and is kept.
  DEALLOCATE (z%sentinel)
  z%tsize = 0

  ! The last node was removed: keep an empty sentinel, so that
  ! later calls to Insert still work.
  IF (.NOT. ASSOCIATED(obj%sentinel)) ALLOCATE (obj%sentinel)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Remove_1

#ifdef DEBUG_VER
!----------------------------------------------------------------------------
!                                                            TreeNodeIsBelow
!----------------------------------------------------------------------------

! Return true if top is node or one of its ancestors.

FUNCTION TreeNodeIsBelow(node, top) RESULT(ans)
  TYPE(TreeNode_), POINTER, INTENT(IN) :: node
  !! the node whose ancestors are searched
  TYPE(TreeNode_), POINTER, INTENT(IN) :: top
  !! the node to find
  LOGICAL(LGT) :: ans
  !! true if top is node or one of its ancestors

  ! internal variable
  TYPE(TreeNode_), POINTER :: x
  CHARACTER(*), PARAMETER :: myName = "TreeNodeIsBelow()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

  ans = .FALSE.
  x => node
  DO WHILE (ASSOCIATED(x))
    IF (ASSOCIATED(x, top)) THEN
      ans = .TRUE.
      EXIT
    END IF
    x => x%parent
  END DO
  x => NULL()

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
END FUNCTION TreeNodeIsBelow
#endif

!----------------------------------------------------------------------------
!                                                                   Remove
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Removes a value from the tree
!
! This routine finds the node that holds `VALUE` and removes it.
! The size of the tree decreases by one.
! If the tree has no such value, nothing changes.
!
! Call it as the generic `obj%Remove(VALUE)`.
!
! Examples
!
! - [test 1](|classes|BinaryTree/examples/Remove_test_1.F90)
!
! See also: [[obj_Remove_1]]

SUBROUTINE obj_Remove_2(obj, VALUE)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree
  TYPE(TreeData_), INTENT(IN) :: VALUE
  !! the value to remove

  ! internal variable
  TYPE(Binary_Tree_Type_Name) :: x

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Remove_2()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  x = obj%GetNode(VALUE)
  CALL obj%Remove(x)
  CALL x%Unlink()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_Remove_2

!----------------------------------------------------------------------------
!                                                            TreeNodeRemove
!----------------------------------------------------------------------------

! Unlink the node z from the tree whose root is obj. z is not freed.

SUBROUTINE TreeNodeRemove(obj, z)
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: obj
  !! root of the tree; changes if z is the root
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: z
  !! the node to unlink; must be in the tree

  ! Internal variable
  TYPE(TreeNode_), POINTER :: y
  LOGICAL(LGT) :: isok, case1, case2

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNodeRemove()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  case1 = .NOT. ASSOCIATED(z%left)
  case2 = .NOT. ASSOCIATED(z%right)

  IF (case1) THEN
    CALL TreeNodeTransplant(obj, z, z%right)

  ELSEIF (case2) THEN
    CALL TreeNodeTransplant(obj, z, z%left)

  ELSE
    y => TreeNodeGetMinPointer(z%right)
    isok = .NOT. ASSOCIATED(y, z%right)

    IF (isok) THEN
      CALL TreeNodeTransplant(obj, y, y%right)
      y%right => z%right
      y%right%parent => y
    END IF

    CALL TreeNodeTransplant(obj, z, y)
    y%left => z%left
    y%left%parent => y
  END IF

  y => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNodeRemove

#ifdef Binary_Tree_Activate_SetID_Method

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Numbers the values of the tree in sorted order
!
! This routine gives each value an id, starting from 1.
! It visits the values in sorted order, smallest first.
! It does nothing if the tree is empty.
!
! @note
! This routine and the `SetID` binding exist only if the macro
! `Binary_Tree_Activate_SetID_Method` is defined.
! Then `TreeData_SetID` must exist for the value type.
! Without the macro, a call to `SetID` does not compile.
! @endnote
!
! Changes:
!
! - 2026-12-14: The binding is compiled only with the macro.
!   Before, it was a silent no-op without the macro.

SUBROUTINE obj_SetID(obj)
  CLASS(Binary_Tree_Type_Name), INTENT(INOUT) :: obj
  !! the tree

  ! internal variable
  INTEGER(I4B) :: id

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetID()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  id = 0
  IF (ASSOCIATED(obj%sentinel)) CALL TreeNode_SetID(obj%sentinel, id)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE obj_SetID

!----------------------------------------------------------------------------
!                                                            TreeNode_SetID
!----------------------------------------------------------------------------

! Number the values below obj in sorted order, after id.

RECURSIVE SUBROUTINE TreeNode_SetID(obj, id)
  TYPE(TreeNode_), POINTER, INTENT(INOUT) :: obj
  !! root of the subtree
  INTEGER(I4B), INTENT(INOUT) :: id
  !! on entry the last id given; on return the last id given

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "TreeNode_SetID()"
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (ASSOCIATED(obj)) THEN
    IF (ASSOCIATED(obj%left)) CALL TreeNode_SetID(obj%left, id)
    id = id + 1
    CALL TreeData_SetID(obj%VALUE, id)
    IF (ASSOCIATED(obj%right)) CALL TreeNode_SetID(obj%right, id)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE TreeNode_SetID

#endif
