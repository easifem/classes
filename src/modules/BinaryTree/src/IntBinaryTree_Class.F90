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

#define  Binary_Tree_Type_Name IntBinaryTree_

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Binary tree of integers
!
! This module defines `IntBinaryTree_`, a binary tree that stores one
! integer at each node.
! It builds the tree from the shared template in `BinaryTree.inc`.
! The node values are of type `IntTreeData_`, from [[IntTreeData_Class]].

MODULE IntBinaryTree_Class
USE IntTreeData_Class, ONLY: TreeData_ => IntTreeData_
USE IntTreeData_Class, ONLY: TreeData_Display => IntTreeData_Display
USE IntTreeData_Class, ONLY: TreeData_eq => IntTreeData_eq
USE IntTreeData_Class, ONLY: TreeData_lt => IntTreeData_lt

#include "./BinaryTree.inc"

END MODULE IntBinaryTree_Class

#undef Binary_Tree_Type_Name
