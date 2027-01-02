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
! date: 2026-11-20
! summary: Parameters of the constitutive models of all solid materials
!   at the quadrature points
!
! A solid material owns its constitutive model and the functions of its
! properties. `GetModelProps` of [[SolidMaterial_]] gives the parameters
! of the model at points. [[MaterialPointProperty_]] keeps these
! parameters at the quadrature points of all elements of a mesh.
!
! The class is a child of [[MeshField_]]: the object itself is the field of
! the parameters of all materials. The models of the materials may differ,
! so the blocks of the elements have different lengths. The model knows
! what each row of a block means.
!
! A kernel uses the class in four steps.
!
! 1. `SetMaterials(materials, medium)` reads the model of each solid
!    material. It also finds the materials whose parameters are functions
!    of space.
! 2. In the pre-processing, `EvaluateProps` evaluates the materials and
!    builds the field. `Export` writes the field to a group of a hdf5 file.
! 3. In the simulation, `SetMaterials` reads the materials again. Then
!    `ImportProps` reads the field back, so the functions are not evaluated
!    again at all points.
! 4. `GetElementProps` gives the parameters of an element, one column per
!    quadrature point.
!
! `EvaluateProps` and `ImportProps` need the number of quadrature points of
! every element. `GetTotalQuadraturePoints_` of [[FEDOF_]] gives it.
! `EvaluateProps` also needs the coordinates of the points if `IsVarying()`
! is true, see [[InitiateQuadraturePoints]].
!
! `ImportProps` compares the file with the materials and the mesh. It also
! evaluates each material again at its first point. A difference means
! that the file is out of date, and `ImportProps` raises a configuration
! error.
!
! @note
! `ImportProps` checks the file in a debug build and in a release build.
! An old file is easy to miss, and its parameters would give wrong
! results. Only a debug build makes the other checks.
! @endnote
!
! @warning
! `ImportProps` does not detect a changed function that has the same value
! at the first point.
! @endwarning
!
! Properties that depend on time are not supported yet. The mass density
! is not a parameter of a model, so this class does not hold it.
!
! Changes:
!   - 2027-01-01: moved from the elastoplasticity kernel to classes
!   - 2027-01-02: child of [[MeshField_]]. `Initiate` of the kernels is now
!     `EvaluateProps`, and their `IMPORT` is now `ImportProps`.

MODULE MaterialPointProperty_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: MaterialPointProperty_

!----------------------------------------------------------------------------
!                                                       MaterialPointRecord_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: What the class knows about one solid material

TYPE :: MaterialPointRecord_
  TYPE(String) :: matName
  !! name of the solid material, used in messages
  TYPE(String) :: modelName
  !! name of its constitutive model
  INTEGER(I4B) :: tProps = 0
  !! number of parameters of the model
  TYPE(String), ALLOCATABLE :: propName(:)
  !! names of the parameters
  LOGICAL(LGT) :: isInputVarying = math%no
  !! true if a property of the model is a function of space
  LOGICAL(LGT) :: isPropsVarying = math%no
  !! true if the parameters differ between points, known after `EvaluateProps`
  REAL(DFP) :: firstPoint(3) = math%zero
  !! first point where the class evaluated the material
  REAL(DFP), ALLOCATABLE :: firstValue(:)
  !! parameters at the first point
END TYPE MaterialPointRecord_

!----------------------------------------------------------------------------
!                                                     MaterialPointProperty_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Parameters of the models of all solid materials at the
!   quadrature points
!
! The object is a [[MeshField_]] on the quadrature points. The block of an
! element has one of three shapes. Here `n_p` is the number of parameters of
! the model of the element, and `nips` its number of quadrature points.
!
! - `[n_p, nips]` if a property of its material is a function of space.
! - `[n_p, 1]` if all properties of its material are constants.
! - Empty if the element has no solid material.
!
! `GetElementProps` copies a block of one column to all points. The caller
! always gets one column per point. The inherited `GetElementValue_` gives
! the block as it is.
!
! The components of the type hold the records of the materials, and the
! material and the points of every element.
!
! @note
! Build the field only with `EvaluateProps`. The inherited `Initiate` only
! allocates, and the inherited `Set`, `Add` and `Insert` do not follow the
! materials.
! @endnote

TYPE, EXTENDS(MeshField_) :: MaterialPointProperty_
  PRIVATE
  INTEGER(I4B) :: medium = 0
  !! medium of the mesh with the solid material of every element
  TYPE(MaterialPointRecord_), ALLOCATABLE :: mat(:)
  !! one record per solid material
  INTEGER(I4B), ALLOCATABLE :: elemMat(:)
  !! solid material of every element, 0 for none
  INTEGER(I4B), ALLOCATABLE :: nips(:)
  !! number of points of every element, 0 for an element without material;
  !! allocated only while the object has the field
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetMaterials => obj_SetMaterials
  !! Read the models and the kinds of the properties of the materials
  PROCEDURE, PUBLIC, PASS(obj) :: EvaluateProps => obj_EvaluateProps
  !! Evaluate the materials and build the field of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the records and the field (overrides the parent)
  FINAL :: obj_Final
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetElementProps => obj_GetElementProps
  !! Get the parameters of an element, one column per point
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPoints => obj_GetTotalPoints
  !! Get the number of points of an element in the field
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalMaterials => &
    obj_GetTotalMaterials
  !! Get the number of solid materials
  PROCEDURE, PUBLIC, PASS(obj) :: IsVarying => obj_IsVarying
  !! True if the parameters of a material (or of any) vary in space
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the materials and their parameters (overrides the parent)
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the field and the records to a hdf5 file (overrides the parent)
  PROCEDURE, PUBLIC, PASS(obj) :: ImportProps => obj_ImportProps
  !! Read the field from a hdf5 file and compare it with the input
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Read the field from a hdf5 file, keep the records (overrides the
  !! parent)
END TYPE MaterialPointProperty_

!----------------------------------------------------------------------------
!                                            SetMaterials@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Read the models and the kinds of the properties of the materials
!
! Keeps the name of the model and the names of its parameters for each
! solid material. It also keeps whether a property of the model is a
! function of space. The materials must have their models, for example
! from `ImportFromToml` of [[SolidMaterial_]].
!
! The method deallocates the old data first. Call `EvaluateProps` or
! `ImportProps` after it. Until then `IsInitiated` is false.
!
! A property that depends on time is a configuration error in a debug
! build.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/SetMaterials_test_1.F90)
!
! See also: [[obj_EvaluateProps]], [[obj_ImportProps]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterials(obj, materials, medium)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property
    TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
    !! solid materials with their models
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium of the mesh with the solid material of every element
  END SUBROUTINE obj_SetMaterials
END INTERFACE

!----------------------------------------------------------------------------
!                                           EvaluateProps@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Evaluate the materials and build the field of the parameters
!
! Evaluates the materials and stores their parameters in the field. The
! material of medium `medium` in an element gives its solid material, see
! [[obj_SetMaterials]].
!
! - If all properties of the material are constants, the method evaluates
!   it once, at the origin. Each of its elements gets one column.
! - Otherwise the method evaluates the material at the quadrature points
!   of each element. `quadField` gives their coordinates.
!
! An element without a solid material gets an empty block. So does an
! inactive element.
!
! Values that a model refuses are a configuration error in a debug build.
! The message gives the number of points and the reason.
!
! @note
! The method uses `quadField` only if `IsVarying()` is true. Then it must
! hold the coordinates of the quadrature points, see
! [[InitiateQuadraturePoints]].
! @endnote
!
! Changes:
!   - 2027-01-02: the name was `Initiate`. The parent class has a generic
!     method with that name.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/EvaluateProps_test_1.F90)
!
! See also: [[obj_SetMaterials]], [[obj_GetElementProps]],
! [[obj_GetTotalQuadraturePoints_]]

INTERFACE
  MODULE SUBROUTINE obj_EvaluateProps(obj, materials, mesh, quadField, &
                                      nips)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property, after `SetMaterials`
    TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
    !! solid materials, the ones of `SetMaterials`
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    TYPE(MeshField_), INTENT(INOUT) :: quadField
    !! coordinates of the quadrature points, used if `IsVarying()`
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of quadrature points of every element, by local number
  END SUBROUTINE obj_EvaluateProps
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Deallocate everything
!
! Releases the field and the records of the materials. After it the object
! is the same as a new one.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Finalizer, calls Deallocate

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetElementProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Get the parameters of an element, one column per point
!
! Returns the parameters in `ans(1:nrow, 1:ncol)`. `nrow` is the number of
! parameters of the model of the element, and `ncol` is equal to `nips`.
! An element without a solid material gives `nrow = 0`.
!
! - If all properties of the material are constants, all columns are
!   equal. `nips` can be any number.
! - Otherwise column `ip` belongs to quadrature point `ip`. `nips` can be
!   at most `GetTotalPoints(iel)`. A debug build raises an error for a
!   larger `nips`.
!
! The routine does not allocate `ans`. Its second size must be at least
! `nips`. If a property is a function of space, it must also be at least
! `GetTotalPoints(iel)`.
!
! Changes:
!   - 2027-01-01: `obj` is `INTENT(IN)`. A debug build raises an error if
!     `nips` is larger than the number of stored points.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/GetElementProps_test_1.F90)
! - [test 2](|classes|MaterialPointProperty/examples/GetElementProps_test_2.F90)
!   the error for a `nips` that is too large
!
! See also: [[obj_GetTotalPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementProps(obj, iel, nips, ans, nrow, ncol)
    CLASS(MaterialPointProperty_), INTENT(IN) :: obj
    !! material point property, after `EvaluateProps` or `ImportProps`
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of points that the caller needs
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! parameters, one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of parameters
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of points, equal to `nips`
  END SUBROUTINE obj_GetElementProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalPoints@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Get the number of points of an element in the field
!
! Returns the number of quadrature points of the element, as given to
! `EvaluateProps` or read from the file. This is also true for a material
! with constant properties, which stores only one column.
!
! The result is 1 for an element without a solid material. It is also 1
! while the object has no field.
!
! Returns:
!   ans : `INTEGER(I4B)`, the number of points, at least 1
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/GetTotalPoints_test_1.F90)
!
! See also: [[obj_GetElementProps]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPoints(obj, iel) RESULT(ans)
    CLASS(MaterialPointProperty_), INTENT(IN) :: obj
    !! material point property
    INTEGER(I4B), INTENT(IN) :: iel
    !! local element number
    INTEGER(I4B) :: ans
    !! number of points
  END FUNCTION obj_GetTotalPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalMaterials@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Get the number of solid materials
!
! Returns the number of solid materials given to `SetMaterials`. The
! result is 0 before `SetMaterials`.
!
! Returns:
!   ans : `INTEGER(I4B)`, the number of solid materials
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/GetTotalMaterials_test_1.F90)
!
! See also: [[obj_SetMaterials]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalMaterials(obj) RESULT(ans)
    CLASS(MaterialPointProperty_), INTENT(IN) :: obj
    !! material point property
    INTEGER(I4B) :: ans
    !! number of solid materials
  END FUNCTION obj_GetTotalMaterials
END INTERFACE

!----------------------------------------------------------------------------
!                                                       IsVarying@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: True if the parameters of a material vary in space
!
! The meaning changes when the field is built.
!
! - Before `EvaluateProps` and `ImportProps`, the result is true if a
!   property of the model is a function of space.
! - After them, the result is true if the parameters differ between the
!   points of the material. A function with the same value everywhere
!   gives false.
!
! Without `imat` the result is true if it is true for any material.
!
! Returns:
!   ans : `LOGICAL(LGT)`, true if the parameters vary
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/IsVarying_test_1.F90)
!
! See also: [[obj_SetMaterials]], [[obj_EvaluateProps]]

INTERFACE
  MODULE PURE FUNCTION obj_IsVarying(obj, imat) RESULT(ans)
    CLASS(MaterialPointProperty_), INTENT(IN) :: obj
    !! material point property
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: imat
    !! number of the solid material; default is any material
    LOGICAL(LGT) :: ans
    !! true if the parameters vary
  END FUNCTION obj_IsVarying
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Display the materials and their parameters
!
! Writes one entry per solid material. An entry has the name of the
! material, its model and the number of parameters. It also tells whether
! the parameters vary in space. If the object has the field, the entry has
! the parameters at the first point too.
!
! The method does not display the blocks of the elements.
!
! Changes:
!   - 2027-01-02: `obj` is `INTENT(INOUT)`, as in the parent class.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property
    CHARACTER(*), INTENT(IN) :: msg
    !! message before the entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Write the field and the records of the materials
!
! Writes these data to the group `group`.
!
! - The datasets of the field, as `Export` of [[AbstractMeshField_]] writes
!   them.
! - `IntR0/tMaterials`: number of solid materials.
! - `IntR1/nips`: number of points of every element.
! - `material<i>`: record of solid material `i`. It holds the name of the
!   model and the names of the parameters. It also holds which values vary
!   and the first point with the parameters there.
!
! Changes:
!   - 2027-01-02: the field is in `group` itself. The kernels wrote it to
!     `group/props`, so their old files cannot be imported.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/Export_test_1.F90)
!
! See also: [[obj_ImportProps]], [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property, after `EvaluateProps`
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! hdf5 file, open for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group of the field
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                      ImportProps@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Read the field written by Export and compare it with the input
!
! Reads the field from the group `group`. Call `SetMaterials` before this
! method.
!
! The method compares the file with the current input. Each difference is a
! configuration error, in a debug build and in a release build.
!
! 1. The materials must have the same models and the same names of the
!    parameters. The same materials must be functions of space.
! 2. Each element must have `nips` points, or 0 without a solid material.
! 3. Each material must have the same parameters at its first point. The
!    method evaluates the material there again.
!
! The object does not read the field after a difference of kind 1 or 2.
! Then `IsInitiated` stays false.
!
! Changes:
!   - 2027-01-01: the messages name the file and the group
!   - 2027-01-02: the name was `IMPORT`. That name now overrides the method
!     of the parent class, which has no `materials` and `nips`.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/ImportProps_test_1.F90)
! - [test 2](|classes|MaterialPointProperty/examples/ImportProps_test_2.F90)
!   the errors for a file that is out of date
!
! See also: [[obj_Export]], [[obj_SetMaterials]],
! [[obj_GetTotalQuadraturePoints_]]

INTERFACE
  MODULE SUBROUTINE obj_ImportProps(obj, materials, hdf5, group, mesh, nips)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property, after `SetMaterials`
    TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
    !! solid materials, the ones of `SetMaterials`
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! hdf5 file, open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group of the field
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of quadrature points of every element, by local number
  END SUBROUTINE obj_ImportProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                           IMPORT@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2027-01-02
! summary: Read the field written by Export, keep the records
!
! Reads the field from the group `group` and overrides the method of the
! parent class. The method of the parent deallocates the object first. This
! one keeps the records of `SetMaterials`, so call `SetMaterials` before it.
!
! The method makes only the first comparison of [[obj_ImportProps]]: the
! models, the names of the parameters and the functions of space. A
! difference is a configuration error, in a debug build and in a release
! build. Then the object does not read the field.
!
! @note
! Use `ImportProps` in a kernel. It also finds a changed property and a
! changed number of quadrature points.
! @endnote
!
! The file does not have the mesh. Without `mesh`, the methods that need
! the mesh do not work, for example `GetElementProps`.
!
! Examples
!
! - [test 1](|classes|MaterialPointProperty/examples/Import_test_1.F90)
!
! See also: [[obj_Export]], [[obj_ImportProps]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, mesh)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property, after `SetMaterials`
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! hdf5 file, open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group of the field
    CLASS(AbstractMesh_), TARGET, OPTIONAL, INTENT(IN) :: mesh
    !! mesh of the field; `obj` keeps a pointer to it
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                            EvalMaterial@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Parameters of a material at points (private)
!
! Sets `props(1:n_p, ip)` at each point `xij(:, ip)`. It adds the number of
! points whose values the model refuses to `nbad`. `reason` keeps the
! reason at the first of them.
!
! Changes:
!   - 2026-12-25: no argument `obj`, because the routine did not use it
!     (elastoplasticity#24)

INTERFACE
  MODULE SUBROUTINE EvalMaterial(materials, imat, xij, props, nbad, reason)
    TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
    !! solid materials
    INTEGER(I4B), INTENT(IN) :: imat
    !! number of the solid material
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one column per point
    REAL(DFP), INTENT(INOUT) :: props(:, :)
    !! parameters, one column per point
    INTEGER(I4B), INTENT(INOUT) :: nbad
    !! number of refused points
    CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: reason
    !! reason at the first refused point
  END SUBROUTINE EvalMaterial
END INTERFACE

!----------------------------------------------------------------------------
!                                         CheckFirstPoint@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Compare each material with its kept parameters at its first
!   point (private)
!
! `ImportProps` calls this routine. The first difference is a configuration
! error, in a debug build and in a release build.

INTERFACE
  MODULE SUBROUTINE CheckFirstPoint(obj, materials, source)
    CLASS(MaterialPointProperty_), INTENT(IN) :: obj
    !! material point property
    TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
    !! solid materials
    CHARACTER(*), INTENT(IN) :: source
    !! where the kept parameters come from, used in the message
  END SUBROUTINE CheckFirstPoint
END INTERFACE

!----------------------------------------------------------------------------
!                                         ElementMaterial@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Set the solid material of every element (private)
!
! Allocates and sets `elemMat` of `obj`, by local element number. An
! inactive element and an element without a solid material get 0.
!
! Changes:
!   - 2026-12-25: the routine sets `elemMat` of `obj`. Before, the callers
!     passed `obj%elemMat` as a second argument, so two arguments shared
!     the same data (elastoplasticity#14).
!   - 2027-01-02: the routine allocates `elemMat` too.

INTERFACE
  MODULE SUBROUTINE ElementMaterial(obj, mesh)
    CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
    !! material point property; the routine sets `elemMat`
    CLASS(AbstractMesh_), INTENT(IN) :: mesh
    !! mesh
  END SUBROUTINE ElementMaterial
END INTERFACE

END MODULE MaterialPointProperty_Class
