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
! date: 9 Aug 2022
! summary: Topology class is defined

MODULE Topology_Class
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                            Topology_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Topology of one element: its type, dimension and node numbers
!
! `Topology_` describes one element.
! It stores the element type, the dimension of the element and the
! node numbers.
! The components are private.
! Use `Initiate` to set them and the `Get` methods to read them.
!
! A new object is empty.
! Its `name` and `xiDimension` are 0 and `nptrs` is not allocated.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)
!
! See also: [[TopologyPointer_]]

TYPE :: Topology_
  PRIVATE
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  !! node numbers of the element, not allocated by default
  INTEGER(I4B) :: name = 0
  !! element type, for example `Triangle3`; 0 by default
  INTEGER(I4B) :: xiDimension = 0
  !! dimension of the element, 0 for a point and 3 for a volume
CONTAINS
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => topo_Initiate
  !! Initiate the topology object
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the topology object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MdEncode => obj_MdEncode
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrs => obj_GetNptrs
  !! Get the nptrs
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Get the name
  PROCEDURE, PUBLIC, PASS(obj) :: GetXiDimension => obj_GetXiDimension
  !! Get the xidimension
  PROCEDURE, PUBLIC, PASS(obj) :: GetNNE => obj_GetNNE
  !! Return the size of nptrs
END TYPE Topology_

PUBLIC :: Topology_

!----------------------------------------------------------------------------
!                                                     TopologyPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a topology object
!
! This type wraps a pointer to a `Topology_`.
! You can build an array of it.
!
! See also: [[Topology_]]

TYPE :: TopologyPointer_
  CLASS(Topology_), POINTER :: ptr => NULL()
  !! pointer to the topology, null by default
END TYPE TopologyPointer_

PUBLIC :: TopologyPointer_

!----------------------------------------------------------------------------
!                                                         Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Sets the node numbers, type and dimension of the topology
!
! This routine stores `nptrs`, `name` and `xiDimension` in `obj`.
! It replaces any earlier content.
! It does not check that the values agree with each other.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE topo_Initiate(obj, nptrs, name, xiDimension)
    CLASS(Topology_), INTENT(INOUT) :: obj
    !! topology object
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the element
    INTEGER(I4B), INTENT(IN) :: name
    !! element type, for example `Triangle3`
    INTEGER(I4B), INTENT(IN) :: xiDimension
    !! dimension of the element
  END SUBROUTINE topo_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Resets the topology to the empty state
!
! This routine sets `name` and `xiDimension` to 0.
! It frees `nptrs` when `nptrs` holds node numbers.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Deallocate_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    CLASS(Topology_), INTENT(INOUT) :: obj
    !! topology object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Prints the topology
!
! This routine prints `msg`, then the element type name, the
! dimension and the node numbers.
! The node numbers go on one row.
! If `nptrs` is not allocated, that row reads `NOT ALLOCATED`.
!
! Changes:
!   - 2026-12-16: You can print an empty topology
!
! Examples
!
! - [test 2](|classes|RefElement/examples/Display_test_2.F90)
! - [test 3](|classes|RefElement/examples/Display_test_3.F90)
!   for an empty topology

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    CHARACTER(*), INTENT(IN) :: msg
    !! title printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to print to, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Returns the topology as a markdown table
!
! The table has three rows.
! They hold the element type name, the dimension and the node numbers.
! If `nptrs` is not allocated, the node row reads `NOT ALLOCATED`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/MdEncode_test_2.F90)

INTERFACE
  MODULE FUNCTION obj_MdEncode(obj) RESULT(ans)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    TYPE(String) :: ans
    !! markdown table
  END FUNCTION obj_MdEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Returns the node numbers of the topology
!
! If `nptrs` is not allocated, the result is an array of size 0.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetNptrs(obj) RESULT(ans)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! node numbers of the element
  END FUNCTION obj_GetNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Returns the element type of the topology
!
! The result is 0 if the topology is empty.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    INTEGER(I4B) :: ans
    !! element type, for example `Triangle3`
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetXidimension@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Returns the dimension of the topology
!
! The dimension is 0 for a point and 1 for a line.
! It is 2 for a face and 3 for a volume element.
! It is 0 if the topology is empty.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION obj_GetXiDimension(obj) RESULT(ans)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    INTEGER(I4B) :: ans
    !! dimension of the element
  END FUNCTION obj_GetXiDimension
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetNNE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Returns the number of nodes of the topology
!
! The result is the size of `nptrs`.
! It is 0 if `nptrs` has no node numbers.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_2.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION obj_GetNNE(obj) RESULT(ans)
    CLASS(Topology_), INTENT(IN) :: obj
    !! topology object
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION obj_GetNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                                      FacetTopology@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 16 June 2021
! summary: Returns the facet topologies of an element
!
! This routine fills `ans` with one topology for each facet of the
! element. A facet is an edge for a 2D element. It is a face for a 3D
! element. For a line, the facets are its two end points.
!
! Each facet gets its element type, its dimension and its node numbers.
! The node numbers come from `nptrs`, so they are global numbers.
! The facets follow the order of the reference element.
!
! @note
! Size `ans` to the number of facets of the element before the call.
! For a hexahedron this is 6.
! @endnote
!
! @warning
! The routine does not support every element type.
! Examples are `Point1`, `Triangle15b`, `Triangle21`, `Tetrahedron20` and
! `Hexahedron64`.
! For these types it leaves `ans` unchanged.
!
! A debug build raises an error for such a type.
! It also raises an error if `ans` is too small.
! @endwarning
!
! Changes:
!   - 2026-12-16: A debug build raises errors; the routine is not `PURE`
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetTopology_test_1.F90)
! - [test 2](|classes|RefElement/examples/GetFacetTopology_test_2.F90)
!   for the errors of a debug build

INTERFACE
  MODULE SUBROUTINE obj_GetFacetTopology(elemType, nptrs, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the element
    TYPE(Topology_), INTENT(INOUT) :: ans(:)
    !! facet topologies, one for each facet
  END SUBROUTINE obj_GetFacetTopology
END INTERFACE

INTERFACE GetFacetTopology
  MODULE PROCEDURE obj_GetFacetTopology
END INTERFACE GetFacetTopology

PUBLIC :: GetFacetTopology

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Topology_Class
