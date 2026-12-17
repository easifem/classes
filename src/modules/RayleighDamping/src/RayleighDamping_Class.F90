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

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Rayleigh damping coefficients alpha and beta at the quadrature
!   points
!
! Rayleigh damping builds the damping matrix element by element:
!
! $$ C = \sum_e \left( \alpha M_e + \beta K_e \right) $$
!
! `M_e` is the mass matrix of the element, with the mass density.
! `K_e` is the elastic stiffness matrix of the element.
! `alpha` and `beta` are parameters of the analysis, not of the
! material. They often come from a damping ratio at chosen frequencies.
!
! [[RayleighDamping_]] reads `alpha` and `beta` from one toml table.
! It keeps them at the quadrature points of all elements in one field.
! A kernel assembles `C` with them.
!
! The toml table looks as follows.
!
! ```toml
! [kernel.rayleighDamping]
! frequency = [1.0, 10.0]                # f1, f2 in Hz (form 1 only)
!
! [kernel.rayleighDamping.dampingRatio]  # form 1: damping ratio
! returnType = "Scalar"
! argType = "Constant"                   # or "Space" with Lua
! value = 0.05
!
! # form 2, instead of dampingRatio in the same spec:
! # [kernel.rayleighDamping.alpha], [kernel.rayleighDamping.beta]
!
! [kernel.rayleighDamping.solid2.alpha]  # spec of solid2 only
! returnType = "Scalar"
! argType = "Constant"
! value = 0.2
! ```
!
! The rules of the table are the following.
!
! - A spec is one set of Rayleigh input. It gives `dampingRatio`
!   (form 1), or `alpha` and/or `beta` (form 2). A missing `alpha` or
!   `beta` is 0. All are `UserFunction_` tables, constant or a function
!   of space.
! - `spec(1)` is the default. The keys written directly under
!   `[kernel.rayleighDamping]` give it. It applies to every solid without
!   its own subtable.
! - Each solid subtable `[kernel.rayleighDamping.<solid>]` gives one more
!   spec. It applies to that solid only and replaces the default as a
!   whole. `<solid>` is a name in `solidMaterialNames`.
! - A solid without a subtable and without a default has no damping.
!   In the example above, solid1 uses `spec(1)` and solid2 uses
!   `spec(2)`.
! - Form 1 needs `frequency = [f1, f2]` at the top, with
!   `0 <= f1 < f2`. With `w = 2 pi f`, it sets
!   `alpha = 2 xi w1 w2 / (w1 + w2)` and `beta = 2 xi / (w1 + w2)`.
!   The damping ratio is then `xi` at `f1` and at `f2`.
! - `f1 = 0` gives `alpha = 0`. This is stiffness proportional damping
!   with the ratio `xi` at `f2`.
!
! These inputs are configuration errors.
!
! - A subtable that is neither a key of a spec nor a solid name.
! - Both forms in one spec.
! - Form 1 without a valid `frequency`.
! - A function of time.
! - A negative `alpha` or `beta` at a point.
!
! A kernel uses the class in four steps.
!
! 1. `ImportFromToml(table, materialNames)` reads the table.
!    `materialNames` is optional; without it only the default spec is
!    allowed.
! 2. In the pre-processing, `Initiate` builds the field and `Export`
!    writes it to a hdf5 file. `Initiate` takes the quadrature points,
!    or `fedof` and `geofedof` if the caller has no such field.
! 3. In the simulation, `IMPORT` reads the field back. The toml file
!    must be the one of the pre-processing. The class does not check
!    this.
! 4. `GetCoeff_` gives `alpha` and `beta` of an element.

MODULE RayleighDamping_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE FEDOF_Class, ONLY: FEDOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: RayleighDamping_
PUBLIC :: RayleighDampingPointer_
PUBLIC :: RayleighDampingDeallocate

!----------------------------------------------------------------------------
!                                                             RayleighSpec_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: One set of Rayleigh input, the default or one solid subtable
!
! A spec holds the functions of one set of Rayleigh input. Form 1 gives
! `ratio`. Form 2 gives `alpha` and/or `beta`.

TYPE :: RayleighSpec_
  TYPE(String) :: name
  !! "default" or the name of the solid, used in messages
  LOGICAL(LGT) :: isRatio = math%no
  !! true if `dampingRatio` is given (form 1)
  LOGICAL(LGT) :: isAlpha = math%no
  !! true if `alpha` is given (form 2)
  LOGICAL(LGT) :: isBeta = math%no
  !! true if `beta` is given (form 2)
  LOGICAL(LGT) :: isVarying = math%no
  !! true if a function of the spec depends on space
  TYPE(UserFunction_) :: ratio, alpha, beta
  !! the functions that are given
END TYPE RayleighSpec_

!----------------------------------------------------------------------------
!                                                           RayleighDamping_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Rayleigh damping coefficients at the quadrature points
!
! `coeff` is a vector field on the quadrature points. Row 1 of an
! element block holds `alpha` and row 2 holds `beta`. The two always
! come together, so one field keeps both.
!
! The block of an element has one of three shapes.
!
! - `[2, 1]` if the spec of its solid does not vary in space.
! - `[2, nips]` if it varies. `nips` is the number of quadrature points.
! - Empty if the element has no damping.

TYPE :: RayleighDamping_
  PRIVATE
  LOGICAL(LGT) :: isDamped = math%no
  !! true if some solid has damping
  LOGICAL(LGT) :: isAlpha = math%no
  !! true if some solid has a mass proportional part
  REAL(DFP) :: omega(2) = math%zero
  !! `2 pi f1` and `2 pi f2` (form 1)
  TYPE(RayleighSpec_), ALLOCATABLE :: spec(:)
  !! `spec(1)` is the default, the others come from solid subtables
  INTEGER(I4B), ALLOCATABLE :: matSpec(:)
  !! spec used by every solid, 0 for no damping
  LOGICAL(LGT) :: isNamed = math%no
  !! true if `ImportFromToml` got the names of the solids
  TYPE(String), ALLOCATABLE :: matName(:)
  !! names of the solids; one entry "all solids" without names
  TYPE(MeshField_) :: coeff
  !! `alpha` (row 1) and `beta` (row 2), 1 or nips columns per element
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml => obj_ImportFromToml
  !! Read the Rayleigh damping table
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Build the field from the mesh and the quadrature points
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Build the field from `fedof` and `geofedof`
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2
  !! Build the field of `alpha` and `beta`
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate everything
  FINAL :: obj_Final
  ! @GetMethods
  PROCEDURE, PASS(obj) :: GetCoeff_1 => obj_GetCoeff_1
  !! `alpha` and `beta` of an element in a real array
  PROCEDURE, PASS(obj) :: GetCoeff_2 => obj_GetCoeff_2
  !! `alpha` and `beta` of an element in two real arrays
  PROCEDURE, PASS(obj) :: GetCoeff_3 => obj_GetCoeff_3
  !! `alpha` and `beta` of an element as two scalar FE variables
  PROCEDURE, PASS(obj) :: GetCoeff_4 => obj_GetCoeff_4
  !! `alpha` and `beta` of an element as one vector FE variable
  GENERIC, PUBLIC :: GetCoeff_ => GetCoeff_1, GetCoeff_2, GetCoeff_3, &
    GetCoeff_4
  !! `alpha` and `beta` of an element, without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: IsActive => obj_IsActive
  !! True if some solid has Rayleigh damping
  PROCEDURE, PUBLIC, PASS(obj) :: IsMassProportional => &
    obj_IsMassProportional
  !! True if some solid has a mass proportional part
  PROCEDURE, PUBLIC, PASS(obj) :: IsVarying => obj_IsVarying
  !! True if a coefficient of some solid varies in space
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the input of every solid
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the field to a group of a hdf5 file
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Read the field from a group of a hdf5 file
END TYPE RayleighDamping_

!----------------------------------------------------------------------------
!                                                    RayleighDampingPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Pointer to RayleighDamping_
!
! `RayleighDampingPointer_` wraps a pointer to a [[RayleighDamping_]].
! Use it to build a vector of pointers.
!
! See also: [[RayleighDampingDeallocate]]

TYPE :: RayleighDampingPointer_
  CLASS(RayleighDamping_), POINTER :: ptr => NULL()
  !! pointer to the Rayleigh damping
END TYPE RayleighDampingPointer_

!----------------------------------------------------------------------------
!                                         ImportFromToml@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Read the Rayleigh damping table
!
! Reads the subtable `rayleighDamping` of `table`. A kernel passes its
! table `[kernel]`. The rules of the specs, the two forms and the
! configuration errors are in the module documentation.
!
! Without the subtable there is no damping, and `IsActive` is false.
!
! `materialNames` is optional. Without it, the class knows no solid
! names. Then only the default spec is allowed, and it applies to every
! element with a material. A solid subtable is a configuration error.
! Call this method again to read another table. It deallocates the
! old data first.
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml(obj, table, materialNames)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping
    TYPE(toml_table), INTENT(INOUT) :: table
    !! table that holds the subtable `rayleighDamping`
    TYPE(String), OPTIONAL, INTENT(IN) :: materialNames(:)
    !! names of the solid materials, in the order of the material numbers
  END SUBROUTINE obj_ImportFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Build the field of alpha and beta from quadrature points
!
! Builds the field `coeff` on the quadrature points of `mesh`. The
! material of medium `medium` in an element gives its solid. The spec
! of that solid gives the values.
!
! - If no function of the spec depends on space, the element gets one
!   value. The method evaluates it once per solid, at the origin.
! - Otherwise the element gets one value per quadrature point.
!   `quadField` gives the points and their coordinates.
!
! A negative `alpha` or `beta` at a point is a configuration error.
!
! @note
! `quadField` is used only if `IsVarying` is true. Then it must hold the
! coordinates of the quadrature points, see [[InitiateQuadraturePoints]].
! @endnote
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]], [[obj_ImportFromToml]], [[obj_GetCoeff_1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, mesh, medium, quadField)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping, after `ImportFromToml`
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium of the mesh with the solid material of every element
    TYPE(MeshField_), INTENT(INOUT) :: quadField
    !! coordinates of the quadrature points, used if `IsVarying`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Build the field of alpha and beta from fedof and geofedof
!
! Builds the field `coeff` like [[obj_Initiate1]]. Use it when the
! caller has no field of quadrature points. The mesh comes from
! `fedof`.
!
! - If `IsVarying` is true, the method builds the quadrature points of
!   all elements from `fedof` and `geofedof`. It deletes them at the
!   end.
! - Otherwise it builds no quadrature points. Every element then gets
!   one value.
!
! Examples
!
! - [test 2](|classes|RayleighDamping/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate1]], [[InitiateQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, fedof, geofedof, medium)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping, after `ImportFromToml`
    TYPE(FEDOF_), INTENT(INOUT) :: fedof
    !! degrees of freedom of the unknown; it gives the mesh and the
    !! quadrature points
    TYPE(FEDOF_), INTENT(INOUT) :: geofedof
    !! degrees of freedom of the geometry
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium of the mesh with the solid material of every element
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Deallocate everything
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Finalizer, calls Deallocate

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Deallocate a vector of RayleighDamping_
!
! Deallocates the data of every entry. Then it deallocates the vector.
! If `obj` is not allocated, nothing happens.
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Ptr_Vector]]

INTERFACE RayleighDampingDeallocate
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(RayleighDamping_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of Rayleigh dampings
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE RayleighDampingDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Deallocate a vector of RayleighDampingPointer_
!
! For each entry with an associated pointer, it deallocates the data of
! the target and nullifies the pointer. Then it deallocates the vector.
! The targets stay in memory. If `obj` is not allocated, nothing
! happens.
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Vector]]

INTERFACE RayleighDampingDeallocate
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(RayleighDampingPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to Rayleigh dampings
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE RayleighDampingDeallocate

!----------------------------------------------------------------------------
!                                                     GetCoeff_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: alpha and beta of an element in a real array
!
! Copies the values of element `iel` into `ans`. `ans(1, 1:ncol)` is
! `alpha` and `ans(2, 1:ncol)` is `beta`. `nrow` is always 2.
!
! - `ncol = 1` if the values are constant on the element.
! - Otherwise `ncol` is the number of quadrature points of the element.
! - An element without damping gives `ncol = 0`.
!
! `ans` needs 2 rows and at least `ncol` columns. The method does not
! allocate.
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/GetCoeff__test_1.F90)
!
! See also: [[obj_GetCoeff_2]], [[obj_GetCoeff_3]], [[obj_GetCoeff_4]]

INTERFACE
  MODULE SUBROUTINE obj_GetCoeff_1(obj, iel, ans, nrow, ncol)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping, after `Initiate` or `IMPORT`
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `ans(1, :)` is alpha, `ans(2, :)` is beta
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows that hold values, always 2
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns that hold values
  END SUBROUTINE obj_GetCoeff_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCoeff_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: alpha and beta of an element in two real arrays
!
! Copies the values of element `iel` into `alpha(1:tsize)` and
! `beta(1:tsize)`.
!
! - `tsize = 1` if the values are constant on the element.
! - Otherwise `tsize` is the number of quadrature points of the element.
! - An element without damping gives `tsize = 0`.
!
! `alpha` and `beta` need at least `tsize` entries. The method does not
! allocate.
!
! Examples
!
! - [test 2](|classes|RayleighDamping/examples/GetCoeff__test_2.F90)
!
! See also: [[obj_GetCoeff_1]], [[obj_GetCoeff_3]], [[obj_GetCoeff_4]]

INTERFACE
  MODULE SUBROUTINE obj_GetCoeff_2(obj, iel, alpha, beta, tsize)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping, after `Initiate` or `IMPORT`
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    REAL(DFP), INTENT(INOUT) :: alpha(:)
    !! mass proportional coefficient, `alpha(1:tsize)`
    REAL(DFP), INTENT(INOUT) :: beta(:)
    !! stiffness proportional coefficient, `beta(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values per coefficient
  END SUBROUTINE obj_GetCoeff_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCoeff_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: alpha and beta of an element as two scalar FE variables
!
! Copies the values of element `iel` into `alpha` and `beta`. Both are
! scalar quadrature variables.
!
! - If the values are constant on the element, the variables are
!   constant with one value.
! - Otherwise they vary in space, with one value per quadrature point.
! - An element without damping gives constant variables equal to 0.
!
! The caller initiates `alpha` and `beta` first, with a capacity of at
! least the number of quadrature points. The method sets `val`, `len`,
! `s`, `tshape` and `varType`. It does not allocate.
!
! @note
! A debug build checks `defineOn`, `rank` and `capacity` of the two
! variables.
! @endnote
!
! Examples
!
! - [test 3](|classes|RayleighDamping/examples/GetCoeff__test_3.F90)
!
! See also: [[obj_GetCoeff_1]], [[obj_GetCoeff_2]], [[obj_GetCoeff_4]]

INTERFACE
  MODULE SUBROUTINE obj_GetCoeff_3(obj, iel, alpha, beta)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping, after `Initiate` or `IMPORT`
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    TYPE(FEVariable_), INTENT(INOUT) :: alpha
    !! mass proportional coefficient, scalar quadrature variable
    TYPE(FEVariable_), INTENT(INOUT) :: beta
    !! stiffness proportional coefficient, scalar quadrature variable
  END SUBROUTINE obj_GetCoeff_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCoeff_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: alpha and beta of an element as one vector FE variable
!
! Copies the values of element `iel` into `fevar`, a vector quadrature
! variable with two components. Component 1 is `alpha` and component 2
! is `beta`.
!
! - If the values are constant on the element, `fevar` is constant with
!   shape `[2]`.
! - Otherwise it varies in space, with shape `[2, nips]`.
! - An element without damping gives a constant `[0, 0]`.
!
! The caller initiates `fevar` first, with a capacity of at least
! `2 * nips`. The method sets `val`, `len`, `s`, `tshape` and
! `varType`. It does not allocate.
!
! @note
! A debug build checks `defineOn`, `rank` and `capacity` of `fevar`.
! @endnote
!
! Examples
!
! - [test 4](|classes|RayleighDamping/examples/GetCoeff__test_4.F90)
!
! See also: [[obj_GetCoeff_1]], [[obj_GetCoeff_2]], [[obj_GetCoeff_3]]

INTERFACE
  MODULE SUBROUTINE obj_GetCoeff_4(obj, iel, fevar)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping, after `Initiate` or `IMPORT`
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! `alpha` and `beta`, vector quadrature variable with 2 components
  END SUBROUTINE obj_GetCoeff_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                       IsActive@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: True if some solid has Rayleigh damping

INTERFACE
  MODULE PURE FUNCTION obj_IsActive(obj) RESULT(ans)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping
    LOGICAL(LGT) :: ans
    !! true if some solid has damping
  END FUNCTION obj_IsActive
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsMassProportional@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: True if some solid has a mass proportional part
!
! The mass proportional part needs the mass density. `alpha` gives it,
! and so does `dampingRatio` with `f1 > 0`.

INTERFACE
  MODULE PURE FUNCTION obj_IsMassProportional(obj) RESULT(ans)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping
    LOGICAL(LGT) :: ans
    !! true if some solid has a nonzero `alpha`
  END FUNCTION obj_IsMassProportional
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsVarying@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: True if a coefficient of some solid varies in space
!
! If it is true, the caller gives the coordinates of the quadrature
! points to `Initiate`.

INTERFACE
  MODULE PURE FUNCTION obj_IsVarying(obj) RESULT(ans)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping
    LOGICAL(LGT) :: ans
    !! true if a function of space is used
  END FUNCTION obj_IsVarying
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display the input of every solid
!
! Shows whether damping is active and the frequency band of form 1.
! For each solid it shows its spec, the form and whether it varies in
! space.

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(RayleighDamping_), INTENT(IN) :: obj
    !! Rayleigh damping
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
! date: 2026-12-17
! summary: Write the field to a group of a hdf5 file
!
! Writes the field to the subgroup `coeff` of `group`.
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping, after `Initiate`
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! opened hdf5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group, for example `"/rayleighDamping/"`
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          IMPORT@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Read the field from a group of a hdf5 file
!
! Reads the field that `Export` wrote to `group`.
!
! @note
! The file must come from the same toml table and the same mesh. The
! method does not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|RayleighDamping/examples/Import_test_1.F90)
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, mesh)
    CLASS(RayleighDamping_), INTENT(INOUT) :: obj
    !! Rayleigh damping, after `ImportFromToml`
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! opened hdf5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group of `Export`
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
  END SUBROUTINE obj_Import
END INTERFACE

END MODULE RayleighDamping_Class
