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

MODULE FaceDataBinaryTreeUtility
USE GlobalData, ONLY: I4B
USE FaceDataBinaryTree_Class
USE FaceData_Class
IMPLICIT NONE
PRIVATE

PUBLIC :: FaceDataBinaryTree_GetArray

CONTAINS

!----------------------------------------------------------------------------
!                                               FaceDataBinaryTree_GetArray
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the nodes of all faces in a tree into an array
!
! Visits every face of the tree `obj`.
! Writes the nodes of a face into the column of `VALUE` given by the id
! of that face.
! Hence the id of each face must lie between 1 and `SIZE(VALUE, 2)`.
!
! @note
! `VALUE` has one column per face.
! Columns of ids that are not in the tree keep their old values.
! @endnote

RECURSIVE SUBROUTINE FaceDataBinaryTree_GetArray(obj, VALUE)
  TYPE(FaceDataBinaryTree_), INTENT(INOUT) :: obj
  !! binary tree of face data
  INTEGER(I4B), INTENT(INOUT) :: VALUE(:, :)
  !! node numbers of the faces, size `4` by the total number of faces

  TYPE(FaceDataBinaryTree_) :: anode
  TYPE(FaceData_), POINTER :: value_ptr
  INTEGER(I4B) :: ii

  IF (.NOT. obj%ASSOCIATED()) RETURN

  ! Get left
  anode = obj%GetNode(opt=-1)
  IF (anode%ASSOCIATED()) THEN
    CALL FaceDataBinaryTree_GetArray(anode, VALUE)
  END IF

  ! Get node value

  value_ptr => obj%GetValuePointer()
  IF (ASSOCIATED(value_ptr)) THEN
    DO ii = 1, SIZE(value_ptr%VALUE)
      VALUE(ii, value_ptr%id) = value_ptr%VALUE(ii)
    END DO
  END IF

  ! Get right
  anode = obj%GetNode(opt=1)
  IF (anode%ASSOCIATED()) THEN
    CALL FaceDataBinaryTree_GetArray(anode, VALUE)
  END IF

  NULLIFY (value_ptr)
  CALL anode%Unlink()

END SUBROUTINE FaceDataBinaryTree_GetArray

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FaceDataBinaryTreeUtility
