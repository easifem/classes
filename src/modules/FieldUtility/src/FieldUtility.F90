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
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Helper routines that act on fields and meshes together
!
! This module holds utility routines that connect a field to a mesh.
! At present it has one routine, [[FieldUtility:VectorFieldSetNodeCoord]].
! It copies the node coordinates of a mesh into a vector field.

MODULE FieldUtility
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE VectorField_Class, ONLY: VectorField_

IMPLICIT NONE

PRIVATE
PUBLIC :: VectorFieldSetNodeCoord

!----------------------------------------------------------------------------
!                                                               SetNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-25
! summary: Set a vector field to the node coordinates of a mesh
!
! This routine copies the coordinates of each mesh node into the vector
! field `obj`.
!
! The routine loops over the local node numbers of `mesh`. It reads the
! coordinates of each node and stores them as the value of `obj` at that
! node. So the global node numbers of the mesh can start at any number
! and can have gaps.
!
! Let `n` be the number of coordinates the mesh gives per node. Let
! `nsd` be the number of space components of `obj`. The routine stores
! `MIN(n, nsd)` coordinates at each node. It ignores extra coordinates,
! and it sets the extra components of `obj` to zero.
!
! @note
! Initiate `obj` on the same mesh before the call.
! @endnote
!
! Changes:
!   - 2026-12-20: Global node numbers no longer have to be `1` to the
!     number of nodes, see easifem/classes#1313.
!   - 2026-12-20: Extra components of `obj` are set to zero, see
!     easifem/classes#1314.
!
! Examples
!
! - [test 1](|classes|FieldUtility/examples/VectorFieldSetNodeCoord_test_1.F90)
! - [test 2](|classes|FieldUtility/examples/VectorFieldSetNodeCoord_test_2.F90)

INTERFACE
  MODULE SUBROUTINE VectorFieldSetNodeCoord(obj, mesh)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field that receives the node coordinates
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
    !! mesh that provides the node coordinates
  END SUBROUTINE VectorFieldSetNodeCoord
END INTERFACE

END MODULE FieldUtility
