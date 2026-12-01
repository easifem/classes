! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!----------------------------------------------------------------------------
!                                                           ElementBlockShape
!----------------------------------------------------------------------------

!> Shape of the block of an element as a rank-2 array
!
! nrow is the first entry of the shape of the block, ncol the product of
! the other entries (1 for a shape of length one). An empty block has a
! zero entry, so nrow or ncol is zero.

PURE SUBROUTINE ElementBlockShape(obj, iel, nrow, ncol)
  CLASS(AbstractMeshField_), INTENT(IN) :: obj
  !! mesh field
  INTEGER(I4B), INTENT(IN) :: iel
  !! index of the block (local element number, 1 for a constant field)
  INTEGER(I4B), INTENT(OUT) :: nrow
  !! first entry of the shape
  INTEGER(I4B), INTENT(OUT) :: ncol
  !! product of the other entries of the shape

  INTEGER(I4B) :: a, b

  a = obj%indxShape(iel)
  b = obj%indxShape(iel + 1) - 1
  nrow = 0
  ncol = 0
  IF (b .LT. a) RETURN
  nrow = obj%ss(a)
  ncol = PRODUCT(obj%ss(a + 1:b))
END SUBROUTINE ElementBlockShape
