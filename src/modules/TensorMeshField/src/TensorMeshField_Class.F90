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

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Field of second order tensors at the quadrature points
!
! [[TensorMeshField_]] is a child of [[MeshField_]]. It stores a second
! order tensor at each quadrature point of each element. Examples are a
! stress, a strain and a deformation gradient.
!
! The block of element `iel` has the shape `[ncomp, nips(iel)]`. Column
! `ip` holds the tensor at quadrature point `ip`. An element with
! `nips(iel) = 0` has an empty block.
!
! The tensor type gives the rows.
!
! - `SymTensor`: a symmetric tensor in Voigt form, `ncomp = 6`. The order
!   is `[11, 22, 33, 12, 23, 13]`, as in `VoigtUtility`.
! - `GeneralTensor`: a tensor without symmetry, `ncomp = 9`. The order is
!   column-major, `[11, 21, 31, 12, 22, 32, 13, 23, 33]`, and
!   `RESHAPE(val(:, ip), [3, 3])` gives the tensor.
!
! The rows always have the 3D length. The Voigt form (a `VoigtForm*`
! constant of `GlobalData`) marks the active components. The other
! components are zero. For a general tensor, the Voigt pair `ij` makes
! both `T(i, j)` and `T(j, i)` active. Use a Full form when the 33 entry
! is not zero. Examples are the stress in plane strain and the
! deformation gradient, with `F33 = 1`.
!
! The Voigt type is `StressTypeVoigt` or `StrainTypeVoigt`. A strain-like
! symmetric tensor has engineering shear entries, `gamma_ij = 2 eps_ij`.
! A general tensor does not use the Voigt type.
!
! `Export` writes the tensor type, the Voigt form and the Voigt type
! after the datasets of the parent. `IMPORT` reads them back.
!
! @note
! `SetElementTensor` and `SetElementFromGradient` set the inactive
! components to zero. The inherited setters (`Set`, `Insert`,
! `SetElementValue`) do not. The inherited `Initiate` methods give a
! field without a tensor type. The methods of this class need the
! `Initiate` with `nips`, a copy of a tensor field, or `IMPORT`. A debug
! build checks this.
! @endnote
!
! `TensorMeshFieldInitiate` of `MeshField_Class` is not related. It makes
! a `MeshField_` with matrix rank.
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Initiate_test_1.F90)
!   `Initiate` of a field of symmetric tensors
! - [test 1](|classes|TensorMeshField/examples/SetElementTensor_test_1.F90)
!   `SetElementTensor`, inactive components zero
! - [test 1](|classes|TensorMeshField/examples/GetElementInvariant__test_1.F90)
!   `GetElementInvariant_` of a stress and a strain

MODULE TensorMeshField_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AbstractMeshField_Class, ONLY: AbstractMeshField_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
IMPLICIT NONE
PRIVATE

PUBLIC :: TensorMeshField_
PUBLIC :: TensorMeshFieldOpt_
PUBLIC :: TypeTensorMeshFieldOpt

!----------------------------------------------------------------------------
!                                                       TensorMeshFieldOpt_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Invariants of GetElementInvariant_
!
! Use the constant [[TypeTensorMeshFieldOpt]], for example
! `TypeTensorMeshFieldOpt%equivalent`. [[obj_GetElementInvariant_]] gives
! the formulas.

TYPE :: TensorMeshFieldOpt_
  INTEGER(I4B) :: trace = 1
  !! trace, `T11 + T22 + T33`
  INTEGER(I4B) :: mean = 2
  !! mean of the diagonal, the trace divided by 3
  INTEGER(I4B) :: norm = 3
  !! Frobenius norm
  INTEGER(I4B) :: equivalent = 4
  !! von Mises equivalent value of a symmetric tensor
  INTEGER(I4B) :: det = 5
  !! determinant
END TYPE TensorMeshFieldOpt_

TYPE(TensorMeshFieldOpt_), PARAMETER :: TypeTensorMeshFieldOpt = &
                                        TensorMeshFieldOpt_()
!! invariants of [[obj_GetElementInvariant_]]

!----------------------------------------------------------------------------
!                                                          TensorMeshField_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Field of second order tensors at the quadrature points
!
! A [[MeshField_]] with `ncomp` rows per quadrature point. It also stores
! the meaning of the rows: the tensor type, the Voigt form and the Voigt
! type. The module documentation describes the layout.
!
! `ncomp` is 0 for a field without a tensor type, for example after an
! inherited `Initiate`.
!
! See also: [[obj_Initiate_TensorMeshField_1]], [[TypeTensorMeshFieldOpt]]

TYPE, EXTENDS(MeshField_) :: TensorMeshField_
  PRIVATE
  INTEGER(I4B) :: tensorType = SymTensor
  !! `SymTensor` (6 rows, Voigt form) or `GeneralTensor` (9 rows,
  !! column-major)
  INTEGER(I4B) :: voigtForm = VoigtForm3D
  !! Voigt form of `GlobalData`, it marks the active components
  INTEGER(I4B) :: voigtType = StressTypeVoigt
  !! `StressTypeVoigt` or `StrainTypeVoigt`; `GeneralTensor` ignores it
  INTEGER(I4B) :: ncomp = 0
  !! number of rows, 6 or 9; 0 if the field has no tensor type
  LOGICAL(LGT) :: isActive(9) = .FALSE.
  !! true for the active rows, `isActive(1:ncomp)`
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PASS(obj) :: Initiate_TensorMeshField_1 => &
    obj_Initiate_TensorMeshField_1
  !! Initiate from the number of quadrature points of each element
  GENERIC, PUBLIC :: Initiate => Initiate_TensorMeshField_1
  !! Generic initiate method, with the methods of the parent
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Copy a field, with its tensor type if it has one (overrides the
  !! parent)
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the field and reset the tensor type (overrides the
  !! parent)
  FINAL :: obj_Final

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTensorType => obj_GetTensorType
  !! Tensor type, `SymTensor` or `GeneralTensor`
  PROCEDURE, PUBLIC, PASS(obj) :: GetVoigtForm => obj_GetVoigtForm
  !! Voigt form of the active components
  PROCEDURE, PUBLIC, PASS(obj) :: GetVoigtType => obj_GetVoigtType
  !! Voigt type, `StressTypeVoigt` or `StrainTypeVoigt`
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalComponents => &
    obj_GetTotalComponents
  !! Number of rows, 6 or 9
  PROCEDURE, PUBLIC, PASS(obj) :: GetActiveComponents_ => &
    obj_GetActiveComponents_
  !! Rows of the active components, without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetElementInvariant_ => &
    obj_GetElementInvariant_
  !! Invariant at the quadrature points of an element, without allocation

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetElementTensor => obj_SetElementTensor
  !! Set the tensors of an element, inactive components zero
  PROCEDURE, PUBLIC, PASS(obj) :: SetElementFromGradient => &
    obj_SetElementFromGradient
  !! Set the small strain or the deformation gradient of an element

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field and its tensor type (overrides the parent)
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the field and its tensor type (overrides the parent)
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the field and its tensor type (overrides the parent)
END TYPE TensorMeshField_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Initiate from the number of quadrature points of each element
!
! Builds the blocks of all elements at once with
! [[AbstractMeshField_Class:obj_Initiate7]] of the parent. The block of
! local element `iel` is `[ncomp, nips(iel)]`. Here `ncomp = 6` for
! `SymTensor` and `ncomp = 9` for `GeneralTensor`. An element with
! `nips(iel) = 0` gets an empty block. All values are zero.
!
! The field is a vector field at the quadrature points. It varies in
! space and has the normal field type.
!
! The name of this specific holds the type name instead of a number. A
! new numbered `Initiate` of the parent then cannot clash with it.
!
! @note
! A debug build checks `SIZE(nips)`, the tensor type, the Voigt form and
! the Voigt type. A release build does not check.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Initiate_test_1.F90)
!   symmetric tensor
! - [test 2](|classes|TensorMeshField/examples/Initiate_test_2.F90)
!   general tensor and an empty block
!
! See also: [[obj_SetElementTensor]], [[obj_GetElementInvariant_]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate_TensorMeshField_1(obj, name, mesh, &
                                                   nips, tensorType, &
                                                   voigtForm, engine, &
                                                   voigtType)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh, the field keeps a pointer to it
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of quadrature points of each local element, 0 for an
    !! empty block
    INTEGER(I4B), INTENT(IN) :: tensorType
    !! `SymTensor` or `GeneralTensor` of `GlobalData`
    INTEGER(I4B), INTENT(IN) :: voigtForm
    !! one of the `VoigtForm*` constants of `GlobalData`
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: voigtType
    !! `StressTypeVoigt` (default) or `StrainTypeVoigt`
  END SUBROUTINE obj_Initiate_TensorMeshField_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy a field, with its tensor type if it has one
!
! Calls `Initiate1` of the parent,
! [[AbstractMeshField_Class:obj_Initiate1]], with the same arguments. If
! `obj2` is a [[TensorMeshField_]], the method also copies the tensor
! type, the Voigt form and the Voigt type. Otherwise the copy has no
! tensor type. It overrides the method of the parent.
!
! Examples
!
! - [test 3](|classes|TensorMeshField/examples/Initiate_test_3.F90)
!
! See also: [[obj_Initiate_TensorMeshField_1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj2
    !! field to copy
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! passed to the parent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! passed to the parent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! passed to the parent
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Deallocate the field and reset the tensor type
!
! Resets the tensor type, the Voigt form and the Voigt type to their
! defaults, and `ncomp` to 0. Then it calls `DEALLOCATE` of
! [[MeshField_]], which releases the field. It overrides the method of
! the parent.
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Finalizer, calls Deallocate

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                           SetComponents@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Set the number of rows and the active rows (private helper)
!
! Sets `ncomp` and `isActive` from the tensor type and the Voigt form.
! An unknown tensor type gives `ncomp = 0`. The constructors and `IMPORT`
! call this routine.

INTERFACE
  MODULE PURE SUBROUTINE obj_SetComponents(obj)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
  END SUBROUTINE obj_SetComponents
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTensorType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Tensor type
!
! Returns `SymTensor` or `GeneralTensor` of `GlobalData`. A field without
! a tensor type also returns `SymTensor`, the default. Use
! [[obj_GetTotalComponents]] to tell them apart.
!
! Returns:
!   ans : INTEGER(I4B) - tensor type
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetTensorType_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTensorType(obj) RESULT(ans)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B) :: ans
    !! tensor type
  END FUNCTION obj_GetTensorType
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetVoigtForm@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Voigt form of the active components
!
! Returns one of the `VoigtForm*` constants of `GlobalData`. A field
! without a tensor type returns the default, `VoigtForm3D`.
!
! Returns:
!   ans : INTEGER(I4B) - Voigt form
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetVoigtForm_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetVoigtForm(obj) RESULT(ans)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B) :: ans
    !! Voigt form
  END FUNCTION obj_GetVoigtForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetVoigtType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Voigt type
!
! Returns `StressTypeVoigt` or `StrainTypeVoigt` of `GlobalData`. A
! general tensor does not use it. A field without a tensor type returns
! the default, `StressTypeVoigt`.
!
! Returns:
!   ans : INTEGER(I4B) - Voigt type
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetVoigtType_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetVoigtType(obj) RESULT(ans)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B) :: ans
    !! Voigt type
  END FUNCTION obj_GetVoigtType
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalComponents@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Number of rows
!
! Returns 6 for `SymTensor` and 9 for `GeneralTensor`. It returns 0 for a
! field without a tensor type.
!
! Returns:
!   ans : INTEGER(I4B) - number of rows, 6, 9 or 0
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetTotalComponents_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalComponents(obj) RESULT(ans)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B) :: ans
    !! number of rows
  END FUNCTION obj_GetTotalComponents
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetActiveComponents_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Rows of the active components
!
! Sets `ans(1:tsize)` to the rows of the active components, in
! increasing order. For `SymTensor` these are the positions of
! `GetVoigtIndex_` of `VoigtUtility`, sorted. Use them to write the
! active components and skip the others.
!
! The routine does not allocate. `SIZE(ans) >= 9` is always enough.
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetActiveComponents__test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetActiveComponents_(obj, ans, tsize)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! rows of the active components in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of active components
  END SUBROUTINE obj_GetActiveComponents_
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetElementInvariant_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Invariant at the quadrature points of an element
!
! Computes an invariant of the tensor at each quadrature point of an
! element. `invariant` is one of [[TypeTensorMeshFieldOpt]].
!
! - `trace`: `T11 + T22 + T33`
! - `mean`: \( \mathrm{tr}\, T / 3 \)
! - `norm`: \( \sqrt{T : T} \)
! - `equivalent`, for a `SymTensor` field. A stress-like tensor gives the
!   von Mises stress \( \sqrt{3/2\, s : s} \). A strain-like tensor
!   gives \( \sqrt{2/3\, e : e} \). Here \( s \) and \( e \) are the
!   deviatoric parts.
! - `det`: \( \det T \)
!
! For a strain-like `SymTensor`, the method halves the shear entries
! first, so the formulas use the tensor strain.
!
! The method does not allocate. It writes `ans(1:tsize)`, where `tsize`
! is the number of quadrature points of the element.
!
! @note
! A debug build checks the tensor type, `invariant` and the size of
! `ans`. A release build does not check, and gives 0 for `equivalent` of
! a general tensor.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/GetElementInvariant__test_1.F90)
!   symmetric stress and strain
! - [test 2](|classes|TensorMeshField/examples/GetElementInvariant__test_2.F90)
!   general tensor
!
! See also: [[TypeTensorMeshFieldOpt]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementInvariant_(obj, globalElement, islocal, &
                                             invariant, ans, tsize)
    CLASS(TensorMeshField_), INTENT(IN) :: obj
    !! tensor field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, local if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B), INTENT(IN) :: invariant
    !! one of `TypeTensorMeshFieldOpt`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! invariant at each quadrature point in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of quadrature points of the element
  END SUBROUTINE obj_GetElementInvariant_
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetElementTensor@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Set the tensors of an element, inactive components zero
!
! Copies `val(1:ncomp, 1:nips)` into the block of the element, like
! `SetElementValue`. The inactive components become zero, whatever
! `val` holds there. Column `ip` of `val` is the tensor at quadrature
! point `ip`, in the order of the module documentation.
!
! @note
! A debug build checks the tensor type and the size of `val`. A release
! build does not check.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/SetElementTensor_test_1.F90)
!
! See also: [[obj_SetElementFromGradient]],
! [[AbstractMeshField_Class:obj_SetElementValue1]]

INTERFACE
  MODULE SUBROUTINE obj_SetElementTensor(obj, globalElement, islocal, val)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, local if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! tensors of the element in `val(1:ncomp, 1:nips)`
  END SUBROUTINE obj_SetElementTensor
END INTERFACE

!----------------------------------------------------------------------------
!                                          SetElementFromGradient@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Set the small strain or the deformation gradient of an element
!
! Sets the tensor at each quadrature point of an element from the
! displacement gradient there. `grad(i, j, ip)` is the derivative of the
! displacement `u_i` with respect to `x_j` at point `ip`. The method
! reads `grad(1:nsd, 1:nsd, 1:nips)`.
!
! - `SymTensor` with `StrainTypeVoigt`: the small strain, with
!   engineering shear entries, by `VoigtStrainFromGradient` of
!   `VoigtUtility`.
! - `GeneralTensor`: the deformation gradient \( F = I + \nabla u \).
!   The active entries outside `1:nsd` are those of the identity, for
!   example `F33 = 1` in 2D with a Full form.
!
! The inactive components become zero, as in [[obj_SetElementTensor]].
!
! The method has no input other than the displacement gradient. These
! fields are an error:
!
! - another tensor type, for example a `SymTensor` with
!   `StressTypeVoigt`;
! - a general tensor with an inactive diagonal entry, because `det F`
!   would be zero. Use `VoigtForm3D` or a Full form for `F`;
! - a field with the axisymmetric form. Its hoop entry needs `u_r / r`.
!
! For these fields, compute the tensors and use [[obj_SetElementTensor]].
!
! @warning
! The gradient does not give `eps33` of plane stress. It stays zero.
! @endwarning
!
! @note
! A debug build checks the field and the size of `grad`. A release build
! does not check.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/SetElementFromGradient_test_1.F90)
!   small strain
! - [test 2](|classes|TensorMeshField/examples/SetElementFromGradient_test_2.F90)
!   deformation gradient
!
! See also: [[obj_SetElementTensor]]

INTERFACE
  MODULE SUBROUTINE obj_SetElementFromGradient(obj, globalElement, &
                                               islocal, grad, nsd)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, local if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    REAL(DFP), INTENT(IN) :: grad(:, :, :)
    !! displacement gradients, `grad(1:nsd, 1:nsd, 1:nips)`
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions, 1, 2 or 3
  END SUBROUTINE obj_SetElementFromGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Display the field and its tensor type
!
! Calls `Display` of [[MeshField_]]. Then it shows the tensor type, the
! Voigt form, the Voigt type and the number of rows. It overrides the
! method of the parent.
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    CHARACTER(*), INTENT(IN) :: msg
    !! title
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Export the field and its tensor type to a hdf5 file
!
! Calls `Export` of [[MeshField_]], which writes the field in `group`.
! Then it writes these datasets in `group`:
!
! - `IntR0/tensorType`
! - `IntR0/voigtForm`
! - `IntR0/voigtType`
!
! It overrides the method of the parent.
!
! @note
! The field needs a tensor type. A debug build checks this. A release
! build does not check.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with write permission
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group that receives the datasets
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          IMPORT@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Import the field and its tensor type from a hdf5 file
!
! Calls `IMPORT` of [[MeshField_]] on the parent component, which reads
! the field. Then it reads the datasets that [[obj_Export]] writes and
! sets the number of rows and the active rows. It overrides the method
! of the parent.
!
! @note
! A debug build checks that the datasets exist and that the blocks have
! 6 or 9 rows. A release build does not check.
! @endnote
!
! Examples
!
! - [test 1](|classes|TensorMeshField/examples/Import_test_1.F90)
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, mesh)
    CLASS(TensorMeshField_), INTENT(INOUT) :: obj
    !! tensor field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with read permission
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group that holds the datasets
    CLASS(AbstractMesh_), TARGET, OPTIONAL, INTENT(IN) :: mesh
    !! mesh of the field; `obj` keeps a pointer to it
  END SUBROUTINE obj_Import
END INTERFACE

END MODULE TensorMeshField_Class
