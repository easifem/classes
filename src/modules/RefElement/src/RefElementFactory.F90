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
! summary: Creates reference elements from an element type
!
! This module has one function, `RefElement_Pointer`.
! It returns a pointer to a new reference element of the right shape.

MODULE RefElementFactory
USE BaseMethod
USE Topology_Class
USE AbstractRefElement_Class
USE RefPoint_Class
USE RefLine_Class
USE RefTriangle_Class
USE RefQuadrangle_Class
USE RefTetrahedron_Class
USE RefHexahedron_Class
USE RefPyramid_Class
USE RefPrism_Class
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                         RefElement_Pointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 27 Aug 2022
! summary: Returns a new reference element for an element type
!
! This function allocates a reference element and returns a pointer to
! it. The reference element depends on the shape of `elemType`.
! Any order of the same shape gives the same linear reference element.
! For example, `Triangle6` gives a `RefTriangle_`.
!
! The shapes are point, line, triangle, quadrangle, tetrahedron,
! hexahedron, prism and pyramid.
! For any other `elemType`, the pointer is null.
!
! The caller owns the new element. Call `DEALLOCATE` on the pointer when
! you no longer need it.
!
! The returned element is not initiated. Call `Initiate` on it.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefElement_Pointer_test_1.F90)

FUNCTION RefElement_Pointer(elemType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type or topology name, for example `Triangle6`
  CLASS(AbstractRefElement_), POINTER :: ans
  !! pointer to the new reference element, null if the shape is unknown
  INTEGER(I4B) :: topoType

  ans => NULL()
  topoType = ElementTopology(elemType)
  SELECT CASE (topoType)
  CASE (Point)
    ALLOCATE (RefPoint_ :: ans)
  CASE (Line)
    ALLOCATE (RefLine_ :: ans)
  CASE (Triangle)
    ALLOCATE (RefTriangle_ :: ans)
  CASE (Quadrangle)
    ALLOCATE (RefQuadrangle_ :: ans)
  CASE (Tetrahedron)
    ALLOCATE (RefTetrahedron_ :: ans)
  CASE (Hexahedron)
    ALLOCATE (RefHexahedron_ :: ans)
  CASE (Prism)
    ALLOCATE (RefPrism_ :: ans)
  CASE (Pyramid)
    ALLOCATE (RefPyramid_ :: ans)
  END SELECT
END FUNCTION RefElement_Pointer

END MODULE RefElementFactory
