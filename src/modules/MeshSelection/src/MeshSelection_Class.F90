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
! You should have received a copy of the GNU General Publi License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: This module defines a data type for mesh selection
!
! MeshSelection_ holds a group of mesh entities, elements or nodes of a
! domain. Boundary conditions and materials use it to select their region.
!
! Changes:
! - 2026-11-06: Documented every method and added tests in examples/
! - 2026-12-24: The selection by box works

MODULE MeshSelection_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: MeshSelectionDeallocate
PUBLIC :: MeshSelectionReallocate
PUBLIC :: MeshSelection_
PUBLIC :: MeshSelectionPointer_
PUBLIC :: MeshSelectionSet
PUBLIC :: MeshSelectionDisplay
PUBLIC :: TypeMeshSelection

!----------------------------------------------------------------------------
!                                                            MeshSelection_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-07
! summary: Datatype for selecting mesh (group of elements) in domain
!
! A selection can be made by mesh ID, element number, node number and
! bounding box. These can be used together.
! Each of them has one list for each dimension: point, curve, surface and
! volume.
! Global node numbers can also be given without a dimension, in `nodeNum`.
!
! The usual order of calls is as follows.
!
! 1. `Initiate` the object.
! 2. `Add` the data of each list.
! 3. Call `Set` to finish the selection.
!
! The `Get` methods with a `dom` argument turn mesh IDs and boxes into
! elements or nodes of the domain.
!
! A box selects the nodes which are inside it or on its sides. It selects an
! element if all nodes of the element are in the box.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Initiate_test_1.F90)
!   initiating, flags and deallocating
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!   getting selected elements
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
!   getting selected nodes

TYPE :: MeshSelection_
  PRIVATE
  LOGICAL(LGT) :: isinit = .FALSE.
  !! True if the instance is initiated
  LOGICAL(LGT) :: ms(4) = .FALSE.
  !! mesh selection
  !! index 1: selection by mesh id
  !! index 2: selection by element number
  !! index 3: selection by node number
  !! index 4: selection by box
  ! TODO: Convert all intvector into allocatable array
  ! and use expand operation instead of append
  TYPE(IntVector_) :: pointMeshID
    !! It denotes the IDs of mesh which has xidim = 0 (point-mesh)
  TYPE(IntVector_) :: curveMeshID
    !! It denotes the IDs of mesh which has xidim = 1 (curve-mesh)
  TYPE(IntVector_) :: surfaceMeshID
    !! It denotes the IDs of mesh which has xidim = 2 (surface-mesh)
  TYPE(IntVector_) :: volumeMeshID
    !! It denotes the IDs of mesh which has xidim = 3 (volume-mesh)
  TYPE(IntVector_) :: pointElemNum
    !! Element number in mesh of points
  TYPE(IntVector_) :: curveElemNum
    !! Element number in mesh of curves
  TYPE(IntVector_) :: surfaceElemNum
    !! Element number in mesh of surfaces
  TYPE(IntVector_) :: volumeElemNum
    !! Element number in mesh of volume
  TYPE(IntVector_) :: pointNodeNum
    !! Global node numbers of dim 0, `Set` appends them to `nodeNum`
  TYPE(IntVector_) :: curveNodeNum
    !! Global node numbers of dim 1, `Set` appends them to `nodeNum`
  TYPE(IntVector_) :: surfaceNodeNum
    !! Global node numbers of dim 2, `Set` appends them to `nodeNum`
  TYPE(IntVector_) :: volumeNodeNum
    !! Global node numbers of dim 3, `Set` appends them to `nodeNum`
  TYPE(IntVector_) :: nodeNum
    !! Global node numbers of the selection, sorted and unique after `Set`
  TYPE(BoundingBox_), ALLOCATABLE :: pointBox(:)
  !! boxes for point
  TYPE(BoundingBox_), ALLOCATABLE :: curveBox(:)
  !! boxes for line
  TYPE(BoundingBox_), ALLOCATABLE :: surfaceBox(:)
  !! boxes for surface
  TYPE(BoundingBox_), ALLOCATABLE :: volumeBox(:)
  !! boxes for volume

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true if the object Is Initiated.
  PROCEDURE, PUBLIC, PASS(obj) :: IsSelectionByMeshID => &
    obj_IsSelectionByMeshID
  !! Returns Is selection by mesh id.
  PROCEDURE, PUBLIC, PASS(obj) :: IsSelectionByElemNum => &
    obj_IsSelectionByElemNum
  !! Returns true if selection by element number Is true.
  PROCEDURE, PUBLIC, PASS(obj) :: IsSelectionByNodeNum => &
    obj_IsSelectionByNodeNum
  !! Returns true if selection by node number Is set to true.
  PROCEDURE, PUBLIC, PASS(obj) :: IsSelectionByBox => &
    obj_IsSelectionByBox
  !! Returns true if selection by box is set to true.
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate an instance of meshSelection
  GENERIC, PUBLIC :: Initiate => Initiate1
  !! Initiate an instance of meshSelection
  PROCEDURE, PRIVATE, PASS(obj) :: Copy => obj_Copy
  !! This routine copies object
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Assignment operator
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate Data
  FINAL :: obj_Final

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Add => obj_Add
  !! Add mesh IDs, elements, nodes or boxes to the selection
  PROCEDURE, PUBLIC, PASS(obj) :: Set => obj_Set
  !! Finish adding data, sorts and removes duplicates
  PROCEDURE, PRIVATE, PASS(obj) :: SetMaterialToMesh1 => &
    obj_SetMaterialToMesh1
  !! Set material to the elements of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: SetMaterialToMesh2 => &
    obj_SetMaterialToMesh2
  !! Set material to the elements of the top mesh
  GENERIC, PUBLIC :: SetMaterialToMesh => &
    SetMaterialToMesh1, SetMaterialToMesh2
  !! Set material to mesh

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from the hdf5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to the HDF5File

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content

  ! @TomlMethods
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate the object from a toml table
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Initiate the object from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Initiate the object from toml

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshID => obj_GetMeshID
  !! Returns the mesh IDs of a dimension with allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshID_ => obj_GetMeshID_
  !! Returns the mesh IDs of a dimension without allocation

  ! @GetElemNumMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalElemNum1 => obj_GetTotalElemNum1
  !! Size of the element list of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalElemNum2 => obj_GetTotalElemNum2
  !! Number of selected elements of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalElemNum3 => obj_GetTotalElemNum3
  !! Size of the element lists of all dimensions
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalElemNum4 => obj_GetTotalElemNum4
  !! Number of selected elements of all dimensions
  GENERIC, PUBLIC :: GetTotalElemNum => GetTotalElemNum1, GetTotalElemNum2, &
    GetTotalElemNum3, GetTotalElemNum4
  !! Returns the number of selected elements
  PROCEDURE, PRIVATE, PASS(obj) :: GetElemNum1 => obj_GetElemNum1
  !! Element list of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetElemNum2 => obj_GetElemNum2
  !! Selected elements of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetElemNum3 => obj_GetElemNum3
  !! Element lists of all dimensions
  PROCEDURE, PRIVATE, PASS(obj) :: GetElemNum4 => obj_GetElemNum4
  !! Selected elements of all dimensions
  GENERIC, PUBLIC :: GetElemNum => GetElemNum1, GetElemNum2, &
    GetElemNum3, GetElemNum4
  !! Returns the selected elements

  ! @GetNodeNumMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalNodeNum1 => obj_GetTotalNodeNum1
  !! Size of nodeNum
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalNodeNum2 => obj_GetTotalNodeNum2
  !! Number of selected nodes of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalNodeNum3 => obj_GetTotalNodeNum3
  !! Number of selected nodes of all dimensions
  GENERIC, PUBLIC :: GetTotalNodeNum => GetTotalNodeNum1, GetTotalNodeNum2, &
    GetTotalNodeNum3
  !! Returns the number of selected nodes
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeNum1 => obj_GetNodeNum1
  !! List `nodeNum`
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeNum2 => obj_GetNodeNum2
  !! Selected nodes of a dimension
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeNum3 => obj_GetNodeNum3
  !! Selected nodes of all dimensions
  GENERIC, PUBLIC :: GetNodeNum => GetNodeNum1, GetNodeNum2, &
    GetNodeNum3
  !! Returns the selected nodes

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsMeshIDAllocated => &
    obj_IsMeshIDAllocated
  !! Returns true if the mesh ID list of a dimension is allocated
  PROCEDURE, PUBLIC, PASS(obj) :: isElemNumAllocated => &
    obj_isElemNumAllocated
  !! Returns true if the element list of a dimension is allocated
  PROCEDURE, PUBLIC, PASS(obj) :: isNodeNumAllocated => &
    obj_isNodeNumAllocated
  !! Returns true if nodeNum is allocated
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Returns the flags of the object
END TYPE MeshSelection_

!----------------------------------------------------------------------------
!                                                            MeshSelection_
!----------------------------------------------------------------------------

TYPE(MeshSelection_), PARAMETER :: TypeMeshSelection = MeshSelection_()

!----------------------------------------------------------------------------
!                                                     MeshSelectionPointer_
!----------------------------------------------------------------------------

TYPE :: MeshSelectionPointer_
  CLASS(MeshSelection_), POINTER :: ptr => NULL()
END TYPE MeshSelectionPointer_

!----------------------------------------------------------------------------
!                                             isInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns true if the object is initiated
!
! The object becomes initiated after `Initiate`, `Import` or
! `ImportFromToml`. `Deallocate` makes it not initiated again.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the object is initiated
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]]

INTERFACE
  MODULE PURE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                    isSelectionByMeshID@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns true if the selection by mesh ID is active
!
! `Initiate` turns the flag on when `isSelectionByMeshID` is true.
! `Add` turns it on when you give `meshID` and `dim`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the selection by mesh ID is active
!
! See also: [[obj_Initiate1]], [[obj_Add]], [[obj_GetParam]]

INTERFACE
  MODULE PURE FUNCTION obj_IsSelectionByMeshID(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsSelectionByMeshID
END INTERFACE

!----------------------------------------------------------------------------
!                                    isSelectionByElemNum@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns true if the selection by element number is active
!
! `Initiate` turns the flag on when `isSelectionByElemNum` is true.
! `Add` turns it on when you give `elemNum` and `dim`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the selection by element number is active
!
! See also: [[obj_Initiate1]], [[obj_Add]], [[obj_GetParam]]

INTERFACE
  MODULE PURE FUNCTION obj_IsSelectionByElemNum(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsSelectionByElemNum
END INTERFACE

!----------------------------------------------------------------------------
!                                   isSelectionByNodeNum@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns true if the selection by node number is active
!
! `Initiate` turns the flag on when `isSelectionByNodeNum` is true.
! `Add` turns it on when you give `nodeNum`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the selection by node number is active
!
! See also: [[obj_Initiate1]], [[obj_Add]], [[obj_GetParam]]

INTERFACE
  MODULE PURE FUNCTION obj_IsSelectionByNodeNum(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsSelectionByNodeNum
END INTERFACE

!----------------------------------------------------------------------------
!                                       isSelectionByBox@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns true if the selection by bounding box is active
!
! `Initiate` turns the flag on when `isSelectionByBox` is true.
! `Add` turns it on when you give `box` and `dim`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the selection by bounding box is active
!
! See also: [[obj_Initiate1]], [[obj_Add]], [[obj_GetParam]]

INTERFACE
  MODULE PURE FUNCTION obj_IsSelectionByBox(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsSelectionByBox
END INTERFACE

!----------------------------------------------------------------------------
!                                             Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Reallocate a vector of MeshSelection_
!
! Makes `obj` a vector of size `tsize`. The generic name is
! `MeshSelectionReallocate`.
!
! 1. If `obj` is not allocated, it allocates `obj` with size `tsize`.
! 2. If `obj` has another size, it deallocates `obj` and allocates it
!    again. The new items stay uninitiated.
! 3. If `obj` already has size `tsize`, it changes nothing. Its items
!    keep their data.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Reallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE MeshSelectionReallocate
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(MeshSelection_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of mesh selections
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of obj
  END SUBROUTINE Reallocate_Vector
END INTERFACE MeshSelectionReallocate

!----------------------------------------------------------------------------
!                                             Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Reallocate a vector of MeshSelectionPointer_
!
! Makes `obj` a vector of size `tsize`. The generic name is
! `MeshSelectionReallocate`.
!
! 1. If `obj` is not allocated, it allocates `obj` with size `tsize`.
! 2. If `obj` has another size, it deallocates `obj` and allocates it
!    again.
! 3. If `obj` already has size `tsize`, it keeps its size.
!
! In every case, it nullifies the `ptr` component of each item. It does
! not deallocate the targets.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Reallocate_test_1.F90)
!
! See also: [[Reallocate_Vector]], [[Deallocate_Ptr_Vector]]

INTERFACE MeshSelectionReallocate
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(MeshSelectionPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of obj
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE MeshSelectionReallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of MeshSelection_
!
! Deallocates the data of each item of `obj`, then deallocates `obj`.
! Nothing happens if `obj` is not allocated. The generic name is
! `MeshSelectionDeallocate`.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Reallocate_test_1.F90)
!
! See also: [[Reallocate_Vector]]

INTERFACE MeshSelectionDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(MeshSelection_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of mesh selections
  END SUBROUTINE Deallocate_Vector
END INTERFACE MeshSelectionDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocate a vector of MeshSelectionPointer_
!
! Deallocates the data of each target that `ptr` points to, and
! nullifies `ptr`. Then it deallocates `obj`. Items with a null `ptr` are
! skipped. Nothing happens if `obj` is not allocated.
!
! @note
! The targets stay allocated as objects. Only their data is deallocated.
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Reallocate_test_1.F90)
!
! See also: [[Reallocate_Ptr_Vector]]

INTERFACE MeshSelectionDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(MeshSelectionPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE MeshSelectionDeallocate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Initiate an instance of MeshSelection_
!
! Initiates `obj` and switches on the selection modes you ask for.
! A mode that you leave out stays off.
!
! 1. Deallocate the old data of `obj`.
! 2. Mark `obj` as initiated.
! 3. Set the four selection flags from the optional arguments.
!
! Add the selected data later with `Add`. Call `Set` when adding is done.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Initiate_test_1.F90)
!
! See also: [[obj_Add]], [[obj_Set]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, isSelectionByMeshID, isSelectionByElemNum, isSelectionByBox, &
    isSelectionByNodeNum)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSelectionByMeshID
    !! selection by mesh ID, default is false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSelectionByElemNum
    !! selection by element number, default is false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSelectionByBox
    !! selection by box, default is false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSelectionByNodeNum
    !! selection by node number, default is false
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Copy an instance of MeshSelection_ by assignment
!
! Copies the selection `obj2` into `obj`. It is the assignment
! `obj = obj2`.
!
! It copies the flags, the mesh IDs, the element numbers, the node numbers
! and the boxes. The copy does not share data with `obj2`.
!
! The copy replaces the old content of `obj`. A list that `obj2` does not
! hold is removed from `obj`. This holds for the box lists too.
!
! Changes:
!   - 2026-11-06: Box lists which are not allocated in obj2 are removed
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Copy_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    CLASS(MeshSelection_), INTENT(IN) :: obj2
    !! source of the copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Deallocate the data of MeshSelection_
!
! Removes every list and turns off all selection flags.
! After the call, `IsInitiated` returns false.
!
! See also: [[obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Finalizer of MeshSelection_
!
! Frees the data of the object when it goes out of scope.
! It does the same as [[obj_Deallocate]]. You never call it yourself.

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Add@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Add mesh IDs, elements, nodes or boxes to the selection
!
! Appends mesh IDs, element numbers, node numbers or bounding boxes to
! the selection. You can give several lists in one call.
!
! Each list goes to the list of the dimension `dim`.
!
! - `meshID` goes to the mesh IDs of that dimension.
! - `elemNum` goes to the element numbers of that dimension.
! - `nodeNum` goes to the node numbers of that dimension. Without `dim`,
!   it goes to the common list `nodeNum`.
! - `box` goes to the boxes of that dimension.
!
! Each list given turns on its selection flag. This holds even if
! `Initiate` did not set the flag.
!
! @note
! Without `dim`, the lists `meshID`, `elemNum` and `box` are ignored.
! They do not turn on their flags.
! @endnote
!
! Duplicates stay in the lists until you call `Set`.
!
! In a debug build, `dim` must be 0, 1, 2 or 3 when it is used.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Add_test_1.F90)
!
! See also: [[obj_Set]], [[obj_GetMeshID]]

INTERFACE
  MODULE SUBROUTINE obj_Add(obj, dom, dim, meshID, box, elemNum, &
                            nodeNum)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim
    !! dimension of the list, 0 to 3; needed by meshID, elemNum and box
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: meshID(:)
    !! mesh IDs to append
    TYPE(BoundingBox_), OPTIONAL, INTENT(IN) :: box(:)
    !! bounding boxes to append
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemNum(:)
    !! global element numbers to append
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nodeNum(:)
    !! global node numbers to append
  END SUBROUTINE obj_Add
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Finish adding data to the selection
!
! Cleans up the selection. Call it after the last `Add`.
!
! 1. It sorts the mesh IDs of each dimension and removes duplicates.
! 2. It sorts the element numbers of each dimension and removes
!    duplicates.
! 3. It appends the node lists of each dimension to `nodeNum`. Then it
!    sorts `nodeNum` and removes duplicates.
!
! The node lists of each dimension stay unchanged. The boxes stay
! unchanged too. Calling `Set` again gives the same selection.
!
! See also: [[obj_Add]], [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Set(obj)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Call Set for each instance of a vector
!
! Calls `Set` on every element of the vector `obj`.
! The generic name of this routine is `MeshSelectionSet`.
!
! See also: [[obj_Set]]

INTERFACE MeshSelectionSet
  MODULE SUBROUTINE obj_Set2(obj)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj(:)
    !! vector of mesh selections
  END SUBROUTINE obj_Set2
END INTERFACE MeshSelectionSet

!----------------------------------------------------------------------------
!                                               SetMaterialToMesh@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-29
! summary: Set the material of the selected elements
!
! Sets the material of `medium` for the selected elements of dimension
! `dim`. It changes the mesh of that dimension in `dom`.
!
! It uses the mesh IDs and the element numbers selected for `dim`.
! It ignores the selections by node number and by bounding box.
!
! A medium is a kind of matter, such as soil or fluid. The material is
! the type within that medium.
!
! @note
! Set the number of media of the mesh before the call, with
! `SetTotalMedium` of the domain.
! @endnote
!
! In a debug build, `dim` must be 0, 1, 2 or 3, and the mesh of that
! dimension must exist.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/SetMaterialToMesh_test_1.F90)
!
! See also: [[obj_SetMaterialToMesh2]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterialToMesh1(obj, dom, dim, medium, material)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(INOUT) :: dom
    !! domain, the materials of its mesh are changed
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the lists and of the mesh, 0 to 3
    INTEGER(I4B), INTENT(IN) :: medium
    !! Medium is like fluid, solid, etc. On a mesh we can have several
    !! overlapping mediums (for example in coupled problem)
    INTEGER(I4B), INTENT(IN) :: material
    !! material number of the medium. For example if medium is soil then
    !! material = 1, 2, 3 represents different types of soils
  END SUBROUTINE obj_SetMaterialToMesh1
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetMaterialToMesh@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-29
! summary: Set the material of the selected elements of the top mesh
!
! Sets the material of `medium` for the selected elements of the top
! mesh of `dom`. The top mesh has the dimension `dom%GetNSD()`.
!
! This is the same as calling [[obj_SetMaterialToMesh1]] with `dim` equal
! to the number of space dimensions of the domain.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/SetMaterialToMesh_test_1.F90)
!
! See also: [[obj_SetMaterialToMesh1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterialToMesh2(obj, dom, medium, material)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(INOUT) :: dom
    !! domain, the materials of its mesh are changed
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    INTEGER(I4B), INTENT(IN) :: material
    !! material number of the medium
  END SUBROUTINE obj_SetMaterialToMesh2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Initiate the object from an HDF5 file
!
! Reads a selection from the group `group` of an open HDF5 file.
! Write the group with `Export` first. The object becomes initiated.
!
! It skips datasets that are missing. A list that is present turns on its
! selection flag. You do not need to call `Set` afterwards.
!
! @note
! Files written before 2026-12-24 have no boxes. The box flag can then be
! true while the object holds no boxes.
! @endnote
!
! In a debug build, `obj` must not be initiated. The file must be open
! with read access.
!
! Changes:
!   - 2026-12-24: The routine reads the boxes
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Export_test_1.F90)
!   exports a selection, then imports it back
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, dom)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection, not initiated
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, it must be open
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! not used
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initiate the object from a toml table
!
! Replaces the content of `obj` with the selection stored in `table`.
! Old data of `obj` is lost.
!
! The table has this form.
!
!```toml
! isSelectionByMeshID = true
! isSelectionByElemNum = false
! isSelectionByNodeNum = false
! isSelectionByBox = false
!
! [meshID]
! point = [1, 2, 3]
! line = [2, 5]
! surface = [1, 3]
! volume = "./meshID_volume.txt"
!
! [elemNum]
! surface = [1, 2, 3]
!
! [nodeNum]
! point = [1, 2, 3]
!
! [box]
! surface = [
!   { xmin = 0.0, xmax = 1.0, ymin = 0.0, ymax = 1.0,
!     zmin = 0.0, zmax = 1.0 },
! ]
!```
!
! Each of the tables `meshID`, `elemNum`, `nodeNum` and `box` is optional.
! Each of the keys `point`, `line`, `surface` and `volume` is optional too.
! A list can also be the name of a text file.
!
! A table which is present sets its flag to true, even if the file says
! false. In a debug build, a true flag without its table is an error.
!
! After reading, it calls `Set` to finish the selection.
!
! Examples
!
! - [test 2](|classes|MeshSelection/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the selection
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! not used
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initiate the object from a toml file
!
! Reads the selection from the table `tomlName` of a toml file.
! The table has the form given in [[obj_ImportFromToml1]].
!
! Give the file by `afile` or by `filename`. If you give `afile`, it must
! be open. In a debug build, a missing table is an error.
!
! Changes:
!   - 2026-12-20: The routine uses `printToml`
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml, dom)
    CLASS(MeshSelection_), INTENT(INOUT) :: obj
    !! mesh selection
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the toml file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, it must be open; give afile or filename
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; give afile or filename
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the table; default is false
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! not used
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Export the object to an HDF5 file
!
! Writes the selection to an open HDF5 file, under the group `group`.
! If `obj` is not initiated, it writes nothing.
!
! It writes these datasets. A list is written only if it holds data.
!
! - `isSelectionByMeshID`, `isSelectionByElemNum`, `isSelectionByNodeNum`
!   and `isSelectionByBox`
! - `PointMeshID`, `CurveMeshID`, `SurfaceMeshID` and `VolumeMeshID`
! - `PointElemNum`, `CurveElemNum`, `SurfaceElemNum` and `VolumeElemNum`
! - `NodeNum`
! - `PointBox`, `CurveBox`, `SurfaceBox` and `VolumeBox`: one column for each
!   box, with xmin, xmax, ymin, ymax, zmin and zmax
! - `PointBoxNSD`, `CurveBoxNSD`, `SurfaceBoxNSD` and `VolumeBoxNSD`: the
!   spatial dimension of each box
!
! @note
! It does not write the node lists of each dimension. Call `Set` before
! `Export` to collect them in `NodeNum`.
! @endnote
!
! In a debug build, the file must be open with write access.
!
! Changes:
!   - 2026-12-24: The routine writes the boxes
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, it must be open with write access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-28
! summary: Display the content of the object
!
! Writes the content of `obj` to the unit `unitNo`.
!
! 1. It writes `msg` and whether `obj` is initiated.
! 2. It writes the four selection flags.
! 3. For each list, it writes whether the list exists, and its content if
!    it exists. These are the mesh ID, element number, node number and
!    bounding box lists of each dimension, and the combined node list
!    `nodeNum`.
!
! If `obj` is not initiated, it stops after step 1.
!
! The generic name is `MeshSelectionDisplay`.
!
! Changes:
!   - 2026-11-06: All lines are written to `unitNo`
!   - 2026-12-20: The routine writes `nodeNum`, and the state of each list
!     only once
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Display_test_1.F90)
!
! See also: [[obj_Display_Vector]], [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    CHARACTER(*), INTENT(IN) :: msg
    !! message to display first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit to write to, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

INTERFACE MeshSelectionDisplay
  MODULE PROCEDURE obj_Display
END INTERFACE MeshSelectionDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Display the content of a vector of MeshSelection_
!
! Writes the content of every item of `obj`, in order. The message of
! item `ii` is `msg` followed by `(ii): `. Each item is written as
! described in [[obj_Display]].
!
! The generic name is `MeshSelectionDisplay`.
!
! Examples
!
! - [test 2](|classes|MeshSelection/examples/Display_test_2.F90)
!
! See also: [[obj_Display]]

INTERFACE MeshSelectionDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(MeshSelection_), INTENT(INOUT) :: obj(:)
    !! vector of mesh selections
    CHARACTER(*), INTENT(IN) :: msg
    !! message to display first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit to write to, default is stdout
  END SUBROUTINE obj_Display_Vector
END INTERFACE MeshSelectionDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Display the content of a vector of MeshSelectionPointer_
!
! Writes `msg`, then handles each item of `obj` in order.
!
! 1. It writes whether the `ptr` component of item `ii` is associated.
! 2. If it is associated, it writes the target as described in
!    [[obj_Display]]. The message is `msg` followed by `(ii): `.
!
! The generic name is `MeshSelectionDisplay`.
!
! Examples
!
! - [test 2](|classes|MeshSelection/examples/Display_test_2.F90)
!
! See also: [[obj_Display]]

INTERFACE MeshSelectionDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(MeshSelectionPointer_), INTENT(INOUT) :: obj(:)
    !! vector of pointers
    CHARACTER(*), INTENT(IN) :: msg
    !! message to display first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit to write to, default is stdout
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE MeshSelectionDisplay

!----------------------------------------------------------------------------
!                                                      GetMeshID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Returns the mesh IDs of a dimension
!
! Returns a copy of the mesh ID list of the dimension `dim`.
!
! The result has size zero if `obj` has no list of this dimension.
! The result also has size zero if `dim` is not in 0 to 3. In a debug
! build, such a `dim` is also an error.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - mesh IDs of dim, size zero if there
!     is no list of dim or dim is not in 0 to 3
!
! See also: [[obj_GetMeshID_]], [[obj_IsMeshIDAllocated]], [[obj_Add]]

INTERFACE
  MODULE FUNCTION obj_GetMeshID(obj, dim) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! mesh IDs of dim
  END FUNCTION obj_GetMeshID
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMeshID_@GetMethods
!----------------------------------------------------------------------------
!> author: Vikas Sharma, Ph. D.
! date: 2026-11-07
! summary: Copies the mesh IDs of a dimension into a preallocated vector
!
! Copies the mesh ID list of the dimension `dim` into `ans`.
! It returns the number of copied values in `tsize`. It does not allocate
! `ans`.
!
! `tsize` is zero if `obj` has no list of this dimension. It is also zero
! if `dim` is not in 0 to 3.
!
! @note
! `ans` must be large enough for the list. Use [[obj_GetMeshID]] to find
! the size.
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetMeshID__test_1.F90)
!
! See also: [[obj_GetMeshID]]

INTERFACE
  MODULE SUBROUTINE obj_GetMeshID_(obj, dim, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list
    INTEGER(I4B), INTENT(INOUT)  :: ans(:)
    !! mesh IDs of given dimension
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! amount of data written in ans
  END SUBROUTINE obj_GetMeshID_
END INTERFACE

!----------------------------------------------------------------------------
!                                              IsMeshIDAllocated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Returns true if the mesh ID list of dim is allocated
!
! Tells whether `obj` holds a mesh ID list for the dimension `dim`.
! The methods `Add`, `Import` and `ImportFromToml` create the list.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the list of `dim` is allocated.
!     It is false if `dim` is not in 0 to 3.
!
! See also: [[obj_GetMeshID]]

INTERFACE
  MODULE PURE FUNCTION obj_IsMeshIDAllocated(obj, dim) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsMeshIDAllocated
END INTERFACE

!----------------------------------------------------------------------------
!                                            isElemNumAllocated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Returns true if the element list of dim is allocated
!
! Tells whether `obj` holds an element number list for the dimension
! `dim`. The methods `Add`, `Import` and `ImportFromToml` create the list.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the list of `dim` is allocated.
!     It is false if `dim` is not in 0 to 3.
!
! See also: [[obj_GetElemNum1]]

INTERFACE
  MODULE PURE FUNCTION obj_IsElemNumAllocated(obj, dim) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsElemNumAllocated
END INTERFACE

!----------------------------------------------------------------------------
!                                             isNodeNumAllocated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Returns true if nodeNum is allocated
!
! Tells whether `obj` holds the combined node list `nodeNum`. It does not
! check the node lists of single dimensions. The method `Set` builds
! `nodeNum`, so this function can be false before `Set`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `nodeNum` is allocated
!
! See also: [[obj_Set]], [[obj_GetNodeNum1]]

INTERFACE
  MODULE PURE FUNCTION obj_IsNodeNumAllocated(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT) :: ans
    !! see Returns
  END FUNCTION obj_IsNodeNumAllocated
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-06
! summary: Returns the flags of the object
!
! Returns the state flags of `obj`.
! Each argument that is present receives its flag.
! Arguments that are absent are skipped.
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/Initiate_test_1.F90)
!   see Test 4
!
! See also: [[obj_IsInitiated]], [[obj_IsSelectionByMeshID]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetParam( &
    obj, isInitiated, isSelectionByBox, isSelectionByMeshID, &
    isSelectionByElemNum, isSelectionByNodeNum)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isInitiated
    !! true if the object is initiated
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isSelectionByBox
    !! true if the selection by box is active
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isSelectionByMeshID
    !! true if the selection by mesh ID is active
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isSelectionByElemNum
    !! true if the selection by element number is active
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isSelectionByNodeNum
    !! true if the selection by node number is active
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Returns the size of the element list of a dimension
!
! Returns the number of entries in the element number list of `dim`.
! It does not count the elements of mesh IDs or boxes.
! For that, use [[obj_GetTotalElemNum2]].
!
! @note
! If `dim` is not in 0 to 3, the result is 0 in a release build.
! A debug build raises an error.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - size of the list, 0 if the list is empty
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetElemNum1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemNum1(obj, dim) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list, 0 to 3
    INTEGER(I4B) :: ans
    !! size of the element list of dim
  END FUNCTION obj_GetTotalElemNum1
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Returns the number of selected elements of a dimension
!
! Returns the number of elements selected in dimension `dim`.
! It adds three counts.
!
! 1. The size of the element number list of `dim`.
! 2. The number of elements in each mesh ID of `dim`, taken from `dom`.
! 3. The number of elements which have all their nodes in a box of `dim`.
!    An element in several boxes is counted once.
!
! An element that is in more than one of these counts is counted each time.
! Selection by node number is not used.
!
! If `dom` has no mesh of dimension `dim`, the mesh IDs and boxes are skipped.
! The result is then the size of the element number list.
!
! Changes:
!   - 2026-11-06: A dimension with no mesh in dom is skipped
!   - 2026-12-24: The selection by box is used
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetElemNum2]]
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
! - [test 2](|classes|MeshSelection/examples/GetElemNum_test_2.F90)
!   selection by box
!
! See also: [[obj_GetElemNum2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemNum2(obj, dim, dom) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the list, 0 to 3
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B) :: ans
    !! number of selected elements of dim
  END FUNCTION obj_GetTotalElemNum2
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Returns the size of the element lists of all dimensions
!
! Returns the number of entries in the element number lists of all
! dimensions. It adds the sizes of the lists for dimensions 0 to 3.
! It does not count the elements of mesh IDs or boxes.
! For that, use [[obj_GetTotalElemNum4]].
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetElemNum3]]
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetElemNum3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemNum3(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B) :: ans
    !! size of the element lists of all dimensions
  END FUNCTION obj_GetTotalElemNum3
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-29
! summary: Returns the number of selected elements of all dimensions
!
! Returns the number of elements selected in all dimensions.
! It adds the counts of [[obj_GetTotalElemNum2]] for dimensions 0 to 3.
!
! If `dom` has no mesh of some dimension, the mesh IDs and boxes of that
! dimension are skipped.
!
! Changes:
!   - 2026-11-06: A dimension with no mesh in dom is skipped
!   - 2026-12-24: The selection by box is used
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetElemNum4]]
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetElemNum4]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemNum4(obj, dom) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B) :: ans
    !! number of selected elements of all dimensions
  END FUNCTION obj_GetTotalElemNum4
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Get the element list of a dimension
!
! Copies the element number list of `dim` into `ans`.
! `tsize` is the number of entries written.
! It is 0 if the list is empty.
!
! It does not use mesh IDs or boxes.
! For that, use [[obj_GetElemNum2]].
!
! @note
! `ans` must be large enough, see [[obj_GetTotalElemNum1]].
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetTotalElemNum1]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum1(obj, dim, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension: 0 point, 1 curve, 2 surface, 3 volume
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! element numbers, size at least `obj%GetTotalElemNum(dim)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of element number
  END SUBROUTINE obj_GetElemNum1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Get the selected elements of a dimension
!
! Copies the selected elements of dimension `dim` into `ans`.
! `tsize` is the number of entries written.
!
! 1. It writes the element number list of `dim`.
! 2. It appends the elements of each mesh ID of `dim`, taken from `dom`.
! 3. It appends the elements which have all their nodes in a box of `dim`.
!    An element in several boxes is written once.
!
! The numbers are global element numbers.
! An element that is in more than one selection is repeated.
! Selection by node number is not used.
!
! If `dom` has no mesh of dimension `dim`, the mesh IDs and boxes are skipped.
! Only the element number list is then written.
!
! @note
! `ans` must be large enough, see [[obj_GetTotalElemNum2]].
! @endnote
!
! Changes:
!   - 2026-11-06: A dimension with no mesh in dom is skipped
!   - 2026-12-24: The selection by box is used
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
! - [test 2](|classes|MeshSelection/examples/GetElemNum_test_2.F90)
!   selection by box
!
! See also: [[obj_GetTotalElemNum2]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum2(obj, dim, dom, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension: 0 point, 1 curve, 2 surface, 3 volume
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! abstract domain
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers, size at least
    !! `obj%GetTotalElemNum(dim, dom)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of element number
  END SUBROUTINE obj_GetElemNum2
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Get the element lists of all dimensions
!
! Copies the element number lists of dimensions 0 to 3 into `ans`, one
! after the other. `tsize` is the number of entries written.
!
! It does not use mesh IDs or boxes.
! For that, use [[obj_GetElemNum4]].
!
! @note
! `ans` must be large enough, see [[obj_GetTotalElemNum3]].
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetTotalElemNum3]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum3(obj, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! element numbers, size at least `obj%GetTotalElemNum()`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to ans
  END SUBROUTINE obj_GetElemNum3
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElemNum@GetElemNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Get the selected elements of all dimensions
!
! Copies the selected elements of dimensions 0 to 3 into `ans`, one
! dimension after the other. `tsize` is the number of entries written.
!
! For each dimension, it writes what [[obj_GetElemNum2]] writes.
! If `dom` has no mesh of some dimension, the mesh IDs and boxes of that
! dimension are skipped.
!
! @note
! `ans` must be large enough, see [[obj_GetTotalElemNum4]].
! @endnote
!
! Changes:
!   - 2026-11-06: A dimension with no mesh in dom is skipped
!   - 2026-12-24: The selection by box is used
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetTotalElemNum4]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum4(obj, dom, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers, size at least `obj%GetTotalElemNum(dom)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to ans
  END SUBROUTINE obj_GetElemNum4
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Returns the size of nodeNum
!
! Returns the number of entries in `nodeNum`, the list of global node
! numbers of the selection.
! It does not count the nodes of mesh IDs, elements or boxes.
! For those, use [[obj_GetTotalNodeNum2]].
!
! @note
! The node lists of each dimension join `nodeNum` only after `Set`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetNodeNum1]], 0 if empty
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
!
! See also: [[obj_GetNodeNum1]], [[obj_Set]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodenum1(obj) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B) :: ans
    !! size of nodeNum
  END FUNCTION obj_GetTotalNodenum1
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Returns the number of selected nodes of a dimension
!
! Returns the number of nodes selected in dimension `dim`.
! It adds four counts.
!
! 1. The size of `nodeNum`, if the selection by node number is active.
!    It is skipped if `onlydim` is true.
! 2. The number of nodes of each mesh ID of `dim`, taken from `dom`.
! 3. The number of nodes of the element number list of `dim`.
!    A node shared by these elements is counted once.
! 4. The number of nodes in the boxes of `dim`.
!    A node in several boxes is counted once.
!
! A node that appears in more than one of these counts is counted each
! time.
!
! If `dom` has no mesh of dimension `dim`, only the count of `nodeNum`
! is returned.
!
! Changes:
!   - 2026-11-06: `onlydim` is read by value, so `.FALSE.` keeps `nodeNum`
!   - 2026-12-24: The selection by box is used
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetNodeNum2]]
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
! - [test 2](|classes|MeshSelection/examples/GetNodeNum_test_2.F90)
!   selection by box
!
! See also: [[obj_GetNodeNum2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodenum2(obj, dim, dom, onlydim) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh and of the lists
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlydim
    !! if true then nodeNum is not counted, default is false
    INTEGER(I4B) :: ans
    !! number of selected nodes of dim
  END FUNCTION obj_GetTotalNodenum2
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Returns the number of selected nodes of all dimensions
!
! Returns the number of nodes selected in all dimensions.
! It adds the counts of [[obj_GetTotalNodeNum2]] for each dimension from 0
! to the spatial dimension of `dom`.
! The size of `nodeNum` is added once.
! Lists of a dimension above the spatial dimension are skipped.
!
! Changes:
!   - 2026-12-24: The selection by box is used
!
! Returns:
!   ans : INTEGER(I4B) - size needed by [[obj_GetNodeNum3]]
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
!
! See also: [[obj_GetNodeNum3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodenum3(obj, dom) RESULT(ans)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B) :: ans
    !! number of selected nodes of all dimensions
  END FUNCTION obj_GetTotalNodenum3
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Get nodeNum
!
! Copies the list `nodeNum` into `ans`.
! `tsize` is the number of entries written.
! It is 0 if the list is empty.
!
! It does not use mesh IDs, element numbers or boxes.
! For those, use [[obj_GetNodeNum2]].
!
! @note
! `ans` must be large enough, see [[obj_GetTotalNodeNum1]].
! The node lists of each dimension join `nodeNum` only after `Set`.
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
!
! See also: [[obj_GetTotalNodeNum1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeNum1(obj, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! node numbers, size at least `obj%GetTotalNodeNum()`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to ans
  END SUBROUTINE obj_GetNodeNum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Get the selected nodes of a dimension
!
! Copies the global node numbers selected in dimension `dim` into `ans`.
! `tsize` is the number of entries written.
!
! 1. It writes `nodeNum`, if the selection by node number is active.
!    It skips this step if `onlydim` is true.
! 2. It appends the nodes of each mesh ID of `dim`, taken from `dom`.
! 3. It appends the nodes of the element number list of `dim`.
! 4. It appends the nodes of the mesh of `dim` which are in the boxes of
!    `dim`. A node on the side of a box is in the box.
!
! The result can hold repeated nodes, see [[obj_GetTotalNodeNum2]].
! If `dom` has no mesh of dimension `dim`, only `nodeNum` is written.
!
! @note
! `ans` must be large enough, see [[obj_GetTotalNodeNum2]].
! @endnote
!
! Changes:
!   - 2026-11-06: `onlydim` is read by value, so `.FALSE.` keeps `nodeNum`
!   - 2026-12-24: The selection by box is used
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
! - [test 2](|classes|MeshSelection/examples/GetNodeNum_test_2.F90)
!   selection by box
!
! See also: [[obj_GetTotalNodeNum2]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeNum2(obj, dim, dom, ans, tsize, onlydim)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh and of the lists
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! node numbers, size at least `obj%GetTotalNodeNum(dim, dom)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to ans
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlydim
    !! if true then nodeNum is not used, default is false
  END SUBROUTINE obj_GetNodeNum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetNodeNum@GetNodeNumMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-31
! summary: Get the selected nodes of all dimensions
!
! Copies the global node numbers selected in all dimensions into `ans`.
! `tsize` is the number of entries written.
!
! For each dimension from 0 to the spatial dimension of `dom`, it writes
! what [[obj_GetNodeNum2]] writes.
! It writes `nodeNum` once.
! The result can hold repeated nodes.
!
! @note
! `ans` must be large enough, see [[obj_GetTotalNodeNum3]].
! @endnote
!
! Changes:
!   - 2026-12-24: The selection by box is used
!
! Examples
!
! - [test 1](|classes|MeshSelection/examples/GetNodeNum_test_1.F90)
!
! See also: [[obj_GetTotalNodeNum3]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeNum3(obj, dom, ans, tsize)
    CLASS(MeshSelection_), INTENT(IN) :: obj
    !! mesh selection
    CLASS(AbstractDomain_), INTENT(IN) :: dom
    !! domain which has the meshes
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! node numbers, size at least `obj%GetTotalNodeNum(dom)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to ans
  END SUBROUTINE obj_GetNodeNum3
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MeshSelection_Class
