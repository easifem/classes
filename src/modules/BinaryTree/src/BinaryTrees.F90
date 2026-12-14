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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Collects the binary tree modules
!
! This module holds no code of its own.
! It re-exports [[IntTreeData_Class]] and [[IntBinaryTree_Class]].
! Use it to get the binary tree of integers with one `USE` line.

MODULE BinaryTrees
USE IntBinaryTree_Class, ONLY: IntBinaryTree_
USE IntTreeData_Class, ONLY: Initiate
USE IntTreeData_Class, ONLY: IntTreeData_
USE IntTreeData_Class, ONLY: IntTreeData_Deallocate
USE IntTreeData_Class, ONLY: IntTreeData_Display
USE IntTreeData_Class, ONLY: IntTreeData_eq
USE IntTreeData_Class, ONLY: IntTreeData_lt
USE IntTreeData_Class, ONLY: IntTreeData_Pointer
IMPLICIT NONE
PRIVATE

PUBLIC :: Initiate
PUBLIC :: IntBinaryTree_
PUBLIC :: IntTreeData_
PUBLIC :: IntTreeData_Deallocate
PUBLIC :: IntTreeData_Display
PUBLIC :: IntTreeData_eq
PUBLIC :: IntTreeData_lt
PUBLIC :: IntTreeData_Pointer

END MODULE BinaryTrees
