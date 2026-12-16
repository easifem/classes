! This program is a part of EASIFEM library
! Copyright (C) 2020-2022  Vikas Sharma, Ph.D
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
! summary: AbstractRefElement Class is implemented

MODULE AbstractRefElement_Class
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTopology_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "AbstractRefElement_Class"

PUBLIC :: AbstractRefElement_
PUBLIC :: AbstractRefElementPointer_
PUBLIC :: AbstractRefElementDisplay
PUBLIC :: AbstractRefElementDeallocate

!----------------------------------------------------------------------------
!                                                       AbstractRefElement_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Abstract base type of all reference elements
!
! `AbstractRefElement_` holds the data common to every reference element.
! These are the nodal coordinates and topology, the element name, the
! basis continuity and the basis interpolation type.
! Child types such as `RefLine_` and `RefTriangle_` extend it.
!
! A child type must implement three deferred methods.
!
! 1. `RefCoord` returns the reference nodal coordinates.
! 2. `GetName` returns the element type.
! 3. `GetFacetElements` returns the facet elements.
!
! Call `Initiate` before you use any other method, except `GetName` and
! `RefCoord`.
!
! Changes:
!   - 2022-08-18

TYPE, ABSTRACT :: AbstractRefElement_
  PRIVATE
  TYPE(ReferenceElement_) :: refelem
  !! reference element: nodes, entity counts and topology
  TYPE(String) :: nameStr
  !! name of the element
  CLASS(BaseContinuity_), ALLOCATABLE :: baseContinuity
  !! continuity or conformity of the basis on the reference element.
  !! The allowed values are H1, HCurl, HDiv and DG.
  CLASS(BaseInterpolation_), ALLOCATABLE :: baseInterpolation
  !! Type of basis functions used for interpolation on the reference
  !! element. The allowed values are
  !! LagrangeInterpolation
  !! HermitInterpolation
  !! SerendipityInterpolation
  !! HierarchyInterpolation
  !! OrthogonalInterpolation
CONTAINS

  ! @DeferredMethods
  PROCEDURE(refelem_RefCoord), DEFERRED, PUBLIC, PASS(obj) :: &
    & RefCoord
  !! Reference coordiante of elements
  !! It depends upon the basis type and basis continuity
  PROCEDURE(refelem_GetName), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetName
  !! returns the name
  PROCEDURE(refelem_GetFacetElements), DEFERRED, PUBLIC, PASS(obj) :: &
    & GetFacetElements
  !! returns the facet elements
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => refelem_Initiate
  !! Initiate an instance
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateFacetElements => &
    refelem_InitiateFacetElements
  !! Initiate the facet elements; GetFacetElements of a child calls it
  PROCEDURE, PUBLIC, PASS(obj) :: GetRefDomain => refelem_GetRefDomain
  !! Returns the reference domain of a basis; RefCoord of a child calls it
  PROCEDURE, PUBLIC, PASS(obj) :: GetTopology => refelem_GetTopology
  !! Get the vector of topology of reference element
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => refelem_Copy
  !! Initiate an instance by copying a reference element
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Assignment operator
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => refelem_Deallocate
  !! Deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: Display => refelem_Display
  !! Display the contents
  PROCEDURE, PUBLIC, PASS(obj) :: MdEncode => refelem_MdEncode
  !! Display the contents
  PROCEDURE, PUBLIC, PASS(obj) :: ReactEncode => refelem_ReactEncode
  !! Display the contents in react components
  PROCEDURE, PUBLIC, PASS(obj) :: GetNNE => refelem_GetNNE
  !! Returns the number of nodes in the element
  PROCEDURE, PUBLIC, PASS(obj) :: GetNSD => refelem_GetNSD
  !! Returns the spatial dimension of reference element
  PROCEDURE, PUBLIC, PASS(obj) :: GetXidimension => refelem_GetXidimension
  !! Returns the xidimension of reference element
  PROCEDURE, PUBLIC, PASS(obj) :: GetElementTopology => &
    & refelem_GetElementTopology
  !! Returns the element topology
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrs => refelem_GetNptrs
  !! Returns the connectivity
  GENERIC, PUBLIC :: GetConnectivity => GetNptrs
  !! Returns the connectivity
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetMatrix => &
    & refelem_GetFacetMatrix
  !! Returns the facet matrix
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeCoord => &
    & refelem_GetNodeCoord
  !! Returns the node coord
  PROCEDURE, PUBLIC, PASS(obj) :: GetInterpolationPoint => &
    & refelem_GetInterpolationPoint
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => refelem_SetParam
    !! Set the parameter at once
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => refelem_GetParam
    !! Set the parameter at once
END TYPE AbstractRefElement_

!----------------------------------------------------------------------------
!                                                AbstractRefElementPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an abstract reference element
!
! This type wraps a pointer to any reference element.
! You can build an array of it to hold elements of different types.
! `GetFacetElements` uses it to return the facets.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetElements_test_1.F90)

TYPE :: AbstractRefElementPointer_
  CLASS(AbstractRefElement_), POINTER :: ptr => NULL()
  !! pointer to the reference element, null by default
END TYPE AbstractRefElementPointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference nodal coordinates of the element
!
! This deferred method returns the coordinates of the nodes of the
! reference element.
! The coordinates depend on the basis interpolation and the basis
! continuity.
! A child type must implement it.
! The shapes that depend on the basis call `GetRefDomain`, so all shapes
! accept the same names.
!
! The result `ans` has one row per spatial direction.
! It has one column per node.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefCoord_test_1.F90)
! - [test 2](|classes|RefElement/examples/RefCoord_test_2.F90)
!
! See also: [[refelem_GetRefDomain]]

ABSTRACT INTERFACE
  FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity) &
    RESULT(ans)
    IMPORT AbstractRefElement_, I4B, DFP
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, for example "Lagrange"
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! basis continuity, for example "H1"
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodal coordinates, one column per node
  END FUNCTION refelem_RefCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Returns the element type of the reference element
!
! This deferred method returns an integer code for the element type.
! The code is one of the element type constants, for example `Line2`
! or `Triangle3`.
! A child type must implement it.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

ABSTRACT INTERFACE
  FUNCTION refelem_GetName(obj) RESULT(ans)
    IMPORT AbstractRefElement_, I4B
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! element type code
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-16
! summary: Returns the facet elements of the reference element
!
! This deferred method returns the facets of the element.
! Each facet is itself a reference element.
! Its nodes are the nodes of that facet in `obj`.
! A child type must implement it.
!
! Changes:
!   - 2026-12-16: The facets have the coordinates of their nodes in `obj`
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetElements_test_1.F90)
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
!   for elements initiated from `xij`
! - [test 5](|classes|RefElement/examples/GetFacetElements_test_5.F90)
!   shows the place of the facets
!
! See also: [[refelem_InitiateFacetElements]]

ABSTRACT INTERFACE
  SUBROUTINE refelem_GetFacetElements(obj, ans)
    IMPORT AbstractRefElement_, AbstractRefElementPointer_
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! pointers to the facet elements
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Initiates the reference element
!
! This routine sets up the reference element for the spatial
! dimension `nsd`.
! It first deallocates any data in `obj`.
!
! You can give the nodal coordinates in two ways.
!
! 1. Pass `xij`. The routine then ignores `baseContinuity` and
!    `baseInterpolation`.
! 2. Omit `xij`. Then pass both `baseContinuity` and `baseInterpolation`.
!    The coordinates come from `RefCoord`.
!
! The element type comes from `GetName` of the child type.
!
! In both cases `obj` stores the coordinates with `nsd` rows.
! `RefCoord` can return fewer rows, for example for a triangle in 3D.
! The routine then fills the other rows with zeros.
! A point always has three rows.
!
! @note
! If `SIZE(xij, 1)` is not `nsd`, the routine raises an error and returns.
! It also raises an error if `xij` is absent and `baseContinuity` or
! `baseInterpolation` is absent.
! @endnote
!
! Changes:
!   - 2026-12-16: `obj` keeps all rows of `xij`
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Initiate_test_1.F90)
! - [test 3](|classes|RefElement/examples/Initiate_test_3.F90)
!   for elements with `nsd` larger than the xi dimension

INTERFACE
  MODULE SUBROUTINE refelem_Initiate(obj, nsd, baseContinuity,  &
    & baseInterpolation, xij)
    CLASS(AbstractRefElement_), INTENT(INOUT) :: obj
    !! reference element
    INTEGER(I4B), INTENT(IN) :: nsd
      !! Spatial dimension of element
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseContinuity
      !! Continuity or Conformity of basis function.
      !! The routine uses it to find the nodal coordinates when `xij`
      !! is absent. If `xij` is present, the routine ignores it.
      !! H1 * Default
      !! HDiv
      !! HCurl
      !! DG
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseInterpolation
      !! Basis function family used for interpolation.
      !! The routine uses it to find the nodal coordinates when `xij`
      !! is absent. If `xij` is present, the routine ignores it.
      !! LagrangeInterpolation, LagrangePolynomial
      !! SerendipityInterpolation, SerendipityPolynomial
      !! HierarchyInterpolation, HierarchyPolynomial
      !! OrthogonalInterpolation, OrthogonalPolynomial
      !! HermitInterpolation, HermitPolynomial
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
      !! Nodal coordinates of the reference element.
      !! It has `nsd` rows, one for each of x, y and z.
      !! Each column holds one node.
      !! If `xij` is present, the routine ignores `baseContinuity`
      !! and `baseInterpolation`.
  END SUBROUTINE refelem_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             InitiateFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiates the facet elements of the reference element
!
! This routine initiates every facet in `ans`.
! `GetFacetElements` of a child type allocates the facets, then calls
! this routine.
!
! Each facet gets these data from `obj`:
!
! 1. the space dimension
! 2. the coordinates of the nodes of the facet
! 3. `baseContinuity` and `baseInterpolation`, if `obj` has them
!
! The facets lie on the boundary of `obj`.
! Their nodes have the order that `GetTopology` of `obj` gives.
!
! The coordinates of a facet have as many rows as those of `obj`.
! A point facet always has three rows. The unused rows are zero.
!
! @note
! Allocate every `ans(ii)%ptr` before the call.
! The facets must be in the order of `GetTopology` of `obj`.
! @endnote
!
! Examples
!
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
! - [test 5](|classes|RefElement/examples/GetFacetElements_test_5.F90)
!
! See also: [[refelem_GetFacetElements]], [[refelem_GetTopology]]

INTERFACE
  MODULE SUBROUTINE refelem_InitiateFacetElements(obj, ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element, already initiated
    TYPE(AbstractRefElementPointer_), INTENT(INOUT) :: ans(:)
    !! facets of `obj`, one allocated pointer for each facet
  END SUBROUTINE refelem_InitiateFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetRefDomain@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the name of the reference domain of a basis
!
! This function returns `"UNIT"` or `"BIUNIT"`.
! `RefCoord` of a triangle, tetrahedron, prism or pyramid uses it to
! select the reference coordinates.
!
! The first four letters of `baseInterpolation` select the domain.
! The match ignores case and leading blanks.
!
! | First four letters | Domain |
! |---|---|
! | `LAGR` | `"UNIT"` |
! | `SERE` | `"UNIT"` |
! | `HIER` or `HEIR` | `"BIUNIT"` |
! | `ORTH` | `"BIUNIT"` |
!
! @note
! The routine raises an error for `HERM`, for any other name, and for a
! `baseContinuity` other than `"H1"`.
! If the program does not stop on errors, the result is then `"UNIT"`.
! @endnote
!
! Examples
!
! - [test 2](|classes|RefElement/examples/RefCoord_test_2.F90)
!
! See also: [[refelem_RefCoord]]

INTERFACE
  MODULE FUNCTION refelem_GetRefDomain(obj, baseInterpolation, &
                                       baseContinuity) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, for example `"HierarchyPolynomial"`
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! basis continuity, must be `"H1"`
    CHARACTER(6) :: ans
    !! name of the domain, `"UNIT"` or `"BIUNIT"`
  END FUNCTION refelem_GetRefDomain
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetTopology@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-16
! summary: Returns the topology of the reference element
!
! This function returns the topology of the entities of the element.
! The entities are the nodes, edges, faces and the cell.
!
! If `xidim` is present, the result holds the entities of that
! dimension and no others.
! Otherwise it holds the entities of all dimensions, ordered by
! dimension.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetTopology_test_1.F90)

INTERFACE
  MODULE FUNCTION refelem_GetTopology(obj, xidim) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! entity dimension, from 0 to the dimension of the element.
    !! Default: all dimensions
    TYPE(ReferenceTopology_), ALLOCATABLE :: ans(:)
    !! topology of the selected entities
  END FUNCTION refelem_GetTopology
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-02
! summary: Copies a reference element into another
!
! This routine copies `obj2` into `obj`.
! It first deallocates `obj`.
! It then copies the reference element data and the name.
! It copies the basis continuity and interpolation when `obj2` has them.
!
! The routine also defines the assignment `obj = obj2`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE refelem_Copy(obj, obj2)
    CLASS(AbstractRefElement_), INTENT(INOUT) :: obj
    !! target reference element
    CLASS(AbstractRefElement_), INTENT(IN) :: obj2
    !! source reference element
  END SUBROUTINE refelem_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-01
! summary: Deallocates the data stored in the reference element
!
! This routine frees the reference element data and clears the name.
! It also deallocates `baseContinuity` and `baseInterpolation`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Deallocate_test_1.F90)

INTERFACE AbstractRefElementDeallocate
  MODULE SUBROUTINE refelem_Deallocate(obj)
    CLASS(AbstractRefElement_), INTENT(INOUT) :: obj
    !! reference element
  END SUBROUTINE refelem_Deallocate
END INTERFACE AbstractRefElementDeallocate

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Prints the reference element
!
! This routine prints `msg`, then the reference element data.
! It then prints the basis continuity and the basis interpolation.
! It prints "NOT ALLOCATED" for a basis setting that is not allocated.
! All lines go to `unitno`.
!
! Changes:
!   - 2026-12-16: The "NOT ALLOCATED" lines also go to `unitno`
!   - 2026-12-16: Removed the argument `notFull`, which had no effect
!
! Examples
!
! - [test 1](|classes|RefElement/examples/Display_test_1.F90)
! - [test 4](|classes|RefElement/examples/Display_test_4.F90)
!   for an element without a basis

INTERFACE AbstractRefElementDisplay
  MODULE SUBROUTINE refelem_Display(obj, msg, unitno)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the element
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output file. Default: the standard output
  END SUBROUTINE refelem_Display
END INTERFACE AbstractRefElementDisplay

!----------------------------------------------------------------------------
!                                                          MdEncode@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Returns the reference element as a Markdown string
!
! This function encodes the reference element data in Markdown.
! It adds a table with the basis continuity and the basis
! interpolation.
! The table shows "NOT ALLOCATED" for a basis setting that is not
! allocated.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/MdEncode_test_1.F90)

INTERFACE
  MODULE FUNCTION refelem_MdEncode(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    TYPE(String) :: ans
    !! Markdown text
  END FUNCTION refelem_MdEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                        ReactEncode@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Returns the reference element as React components
!
! This function encodes the reference element for a React (MDX) page.
! The text has tables for the element data and the nodal coordinates.
! The topologies are in tabs.
!
! The last table has the basis continuity and the basis interpolation.
! It shows "NOT ALLOCATED" for a basis setting that is not allocated.
!
! Changes:
!   - 2026-12-16: The function returns the text of the element
!
! Examples
!
! - [test 1](|classes|RefElement/examples/ReactEncode_test_1.F90)
!
! See also: [[refelem_MdEncode]]

INTERFACE
  MODULE FUNCTION refelem_ReactEncode(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    TYPE(String) :: ans
    !! React (MDX) text
  END FUNCTION refelem_ReactEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                                NNE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-01
! summary: Returns the total number of nodes in the reference element
!
! This function returns the number of nodes of the reference element.
! It is elemental, so `obj` can be an array.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetNNE_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION refelem_GetNNE(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION refelem_GetNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetNSD@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Returns the spatial dimension of the reference element
!
! This function returns the spatial dimension `nsd` of the reference
! element.
! This is the number of coordinates of each node.
! It is elemental, so `obj` can be an array.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetNSD_test_1.F90)
!
! See also: [[refelem_GetXidimension]]

INTERFACE
  MODULE ELEMENTAL FUNCTION refelem_GetNSD(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! spatial dimension
  END FUNCTION refelem_GetNSD
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetXidimension@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Returns the xi dimension of the reference element
!
! This function returns the xi dimension of the reference element.
! This is the dimension of the element itself.
! It is 1 for a line, 2 for a triangle and 3 for a tetrahedron.
! It can be smaller than the spatial dimension.
! It is elemental, so `obj` can be an array.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetXidimension_test_1.F90)
!
! See also: [[refelem_GetNSD]]

INTERFACE
  MODULE ELEMENTAL FUNCTION refelem_GetXidimension(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! xi dimension
  END FUNCTION refelem_GetXidimension
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetElementTopology@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Returns the element topology of the reference element
!
! This function returns the topology of the element, such as line,
! triangle, quadrangle or tetrahedron.
! It derives the value from the element type.
! It returns 0 if the element type is not known.
! It is elemental, so `obj` can be an array.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetElementTopology_test_1.F90)
!
! See also: [[refelem_GetTopology]]

INTERFACE
  MODULE ELEMENTAL FUNCTION refelem_GetElementTopology(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! element topology
  END FUNCTION refelem_GetElementTopology
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-16
! summary: Returns the connectivity of the reference element
!
! This function returns the local node numbers of the reference element.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetNptrs_test_1.F90)

INTERFACE
  MODULE FUNCTION refelem_GetNptrs(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local node numbers of the element
  END FUNCTION refelem_GetNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFacetMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns the facet matrix of the reference element
!
! This function returns one row per facet of the reference element.
! The columns of each row are:
!
! 1. element type of the facet
! 2. xi dimension of the facet
! 3. number of nodes `nns` of the facet
! 4. local node numbers of the facet, in columns 4 to `nns + 3`
!
! The matrix has `3 + MAX(nns)` columns.
! Unused entries are 0.
! A point gives a matrix with 0 rows.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetMatrix_test_1.F90)
!
! See also: [[refelem_GetFacetElements]]

INTERFACE
  MODULE FUNCTION refelem_GetFacetMatrix(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! facet matrix, one row per facet
  END FUNCTION refelem_GetFacetMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LocalNodeCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Returns the node coordinates of the reference element
!
! This function returns a copy of the nodal coordinates of the
! reference element.
! Each column holds one node.
! After `Initiate` there are `nsd` rows, or three rows for a point.
! If the coordinates are not set, the result has shape `(0, 0)`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetNodeCoord_test_1.F90)
!
! See also: [[refelem_GetInterpolationPoint]]

INTERFACE
  MODULE FUNCTION refelem_GetNodeCoord(obj) RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! node coordinates, one node per column
  END FUNCTION refelem_GetNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-28
! summary: Returns the interpolation points on the reference element
!
! This function returns the interpolation points of the given `order`
! on the reference element.
! Each column holds one point.
! The points use the nodal coordinates of the element.
!
! For a point element, the result is a single column of three zeros.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetInterpolationPoint_test_1.F90)
!
! See also: [[refelem_GetNodeCoord]]

INTERFACE
  MODULE FUNCTION refelem_GetInterpolationPoint(obj, order, ipType, layout) &
     & RESULT(ans)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! type of the interpolation point, such as `Equidistance`
    CHARACTER(*), INTENT(IN) :: layout
    !! ordering of the points, such as `"VEFC"` or `"INCREASING"`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! interpolation points, one point per column
  END FUNCTION refelem_GetInterpolationPoint
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-08
! summary: Sets parameters of the reference element
!
! This routine sets the data of the reference element.
! It changes the data whose argument is present.
! The other data stay as they are.
!
! The routine applies the arguments in this order:
!
! 1. `xij`, `entityCounts`, `xidimension`, `name`, `nameStr`, `nsd`
! 2. `topology`
! 3. `baseContinuity` and `baseInterpolation`
! 4. `refelem`
!
! @note
! If `refelem` is present, it replaces the whole reference element
! data of `obj`. This includes the values set by the other arguments
! of the same call, except `nameStr`, `baseContinuity` and
! `baseInterpolation`.
! @endnote
!
! Examples
!
! - [test 1](|classes|RefElement/examples/SetParam_test_1.F90)
!
! See also: [[refelem_GetParam]]

INTERFACE
  MODULE SUBROUTINE refelem_SetParam(&
    & obj, &
    & xij, &
    & entityCounts, &
    & xidimension, &
    & name, &
    & nameStr, &
    & nsd, &
    & topology, &
    & baseContinuity,  &
    & baseInterpolation, &
    & refelem)
    CLASS(AbstractRefElement_), INTENT(INOUT) :: obj
    !! reference element
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates, one node per column
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: entityCounts(4)
    !! number of entities of dimension 0 to 3
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidimension
    !! xi dimension of the element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: name
    !! element type
    CHARACTER(*), OPTIONAL, INTENT(IN) :: nameStr
    !! name of the element as a string
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! spatial dimension of the element
    TYPE(ReferenceTopology_), OPTIONAL, INTENT(IN) :: topology(:)
    !! topology of the entities. It replaces the current topology.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseContinuity
    !! continuity or conformity of the basis function:
    !! `"H1"` (default), `"HDiv"`, `"HCurl"` or `"DG"`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseInterpolation
    !! basis function family used for interpolation:
    !! `"LagrangeInterpolation"`, `"LagrangePolynomial"`,
    !! `"SerendipityInterpolation"`, `"SerendipityPolynomial"`,
    !! `"HierarchyInterpolation"`, `"HierarchyPolynomial"`,
    !! `"OrthogonalInterpolation"`, `"OrthogonalPolynomial"`,
    !! `"HermitInterpolation"` or `"HermitPolynomial"`
    TYPE(ReferenceElement_), OPTIONAL, INTENT(IN) :: refelem
    !! reference element data. It replaces the data of `obj`.
  END SUBROUTINE refelem_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-08
! summary: Gets parameters of the reference element
!
! This routine copies the data of the reference element into the
! arguments that are present.
! It leaves the absent arguments alone.
!
! If `xij` or `topology` has no data in `obj`, the routine leaves that
! argument as it is.
! If `baseContinuity` or `baseInterpolation` is not set in `obj`, the
! routine raises an error.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetParam_test_1.F90)
!
! See also: [[refelem_SetParam]]

INTERFACE
  MODULE SUBROUTINE refelem_GetParam(&
    & obj, &
    & xij, &
    & entityCounts, &
    & xidimension, &
    & name, &
    & nameStr, &
    & nsd, &
    & topology, &
    & baseContinuity,  &
    & baseInterpolation, &
    & refelem)
    CLASS(AbstractRefElement_), INTENT(IN) :: obj
    !! reference element
    REAL(DFP), OPTIONAL, ALLOCATABLE, INTENT(OUT) :: xij(:, :)
    !! nodal coordinates, one node per column
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: entityCounts(4)
    !! number of entities of dimension 0 to 3
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: xidimension
    !! xi dimension of the element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: name
    !! element type
    TYPE(String), OPTIONAL, INTENT(OUT) :: nameStr
    !! name of the element as a string
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nsd
    !! spatial dimension of the element
    TYPE(ReferenceTopology_), OPTIONAL, ALLOCATABLE, INTENT(OUT) :: &
      topology(:)
    !! topology of the entities
    TYPE(String), OPTIONAL, INTENT(OUT) :: baseContinuity
    !! continuity or conformity of the basis function:
    !! "H1", "HDiv", "HCurl" or "DG"
    TYPE(String), OPTIONAL, INTENT(OUT) :: baseInterpolation
    !! basis function family used for interpolation:
    !! LagrangeInterpolation, LagrangePolynomial,
    !! SerendipityInterpolation, SerendipityPolynomial,
    !! HierarchyInterpolation, HierarchyPolynomial,
    !! OrthogonalInterpolation, OrthogonalPolynomial,
    !! HermitInterpolation or HermitPolynomial
    TYPE(ReferenceElement_), OPTIONAL, INTENT(OUT) :: refelem
    !! reference element data
  END SUBROUTINE refelem_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractRefElement_Class
