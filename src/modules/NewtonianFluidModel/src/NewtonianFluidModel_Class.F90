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

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Newtonian fluid model
!
! This module defines the class [[NewtonianFluidModel_]].
! It models a fluid whose dynamic viscosity is a constant.
!
! It also defines [[NewtonianFluidModelPointer_]], a type that holds
! a pointer to a model.

MODULE NewtonianFluidModel_Class
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table

IMPLICIT NONE

PRIVATE

PUBLIC :: NewtonianFluidModel_
PUBLIC :: NewtonianFluidModelPointer_

!----------------------------------------------------------------------------
!                                                       NewtonianFluidModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: A class for modeling Newtonian fluids
!
! `NewtonianFluidModel_` defines a Newtonian fluid.
! It extends `AbstractFluidMechanicsModel_`.
!
! The model stores one number, the dynamic viscosity `mu`.
! The viscosity does not depend on the stress or the strain rate.
! Its default value is 0.
!
! Use [[NewtonianFluidModel_:Initiate]] (or `ImportFromToml`) to set the
! name and the viscosity and to initiate the model.
!
! @todo
! The dynamic viscosity of a real fluid depends on the temperature.
! Add this to the class for non-isothermal flow.
! @endtodo

TYPE, EXTENDS(AbstractFluidMechanicsModel_) :: NewtonianFluidModel_
  PRIVATE
  REAL(DFP) :: mu = 0.0_DFP
  !! dynamic viscosity of the fluid
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the model with its name and dynamic viscosity
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_FINAL

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display

  ! IO:
  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export

  ! IO:
  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from the toml

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetDynamicViscosity => &
    obj_GetDynamicViscosity
    !! Get the dynamic viscosity
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetDataSize => obj_GetDataSize
  !! Get size of data
  PROCEDURE, PUBLIC, PASS(obj) :: GetData => obj_GetData
  !! Get the data

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set parameter
  PROCEDURE, PUBLIC, PASS(obj) :: SetData => obj_SetData
  !! Set data
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateData => obj_UpdateData
  !! Get updated data
END TYPE NewtonianFluidModel_

!----------------------------------------------------------------------------
!                                                 NewtonianFluidModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a [[NewtonianFluidModel_]]
!
! Use this type to build arrays of pointers to Newtonian fluid models.

TYPE :: NewtonianFluidModelPointer_
  CLASS(NewtonianFluidModel_), POINTER :: ptr => NULL()
  !! pointer to a Newtonian fluid model, null by default
END TYPE NewtonianFluidModelPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-21
! summary: Initiate the Newtonian fluid model
!
! This routine sets the name and the dynamic viscosity of the model,
! and marks the model as initiated. It deallocates `obj` first, so a
! second call replaces the data.
!
! The default name is `"NewtonianFluidModel"`, a name that
! [[MaterialFactory:FluidMechanicsModelFactory]] accepts.
!
! Changes:
!   - 2026-12-21: New method. Before, the model could be initiated only
!     with `SetIsInitiated` (#1257).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/Initiate_test_1.F90)
!
! See also: [[NewtonianFluidModel_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dynamicViscosity, name)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    REAL(DFP), INTENT(IN) :: dynamicViscosity
    !! dynamic viscosity of the fluid
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! name of the model; default "NewtonianFluidModel"
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Deallocate data stored in the object
!
! This routine sets the dynamic viscosity to 0.
! It also deallocates the data of the parent class.
! Afterwards the object is not initiated.
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Finalizer of the Newtonian fluid model
!
! The compiler calls this routine when the object goes out of scope.
! It calls `Deallocate`.
!
! See also: [[NewtonianFluidModel_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Initiate the Newtonian fluid model from an HDF5 file
!
! This routine reads the two datasets that
! [[NewtonianFluidModel_:Export]] writes into the group `group`.
!
! 1. `name` holds the name of the model.
! 2. `dynamicViscosity` holds the dynamic viscosity.
!
! It deallocates `obj` first, so the data of an initiated model is
! replaced. Then it initiates the model with
! [[NewtonianFluidModel_:Initiate]].
!
! In debug builds it checks that the file is open with read permission.
! A group without the two datasets is a user error: a debug build raises
! an error and returns, with `obj` not initiated. A release build does
! not check it.
!
! Changes:
!   - 2026-12-21: The routine reads the model. Before, it was a stub
!     that read nothing (#1256).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/Import_test_1.F90)
!
! See also: [[NewtonianFluidModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file to read from
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Export the Newtonian fluid model to an HDF5 file
!
! This routine writes two datasets into the group `group`.
!
! 1. `name` holds the name of the model.
! 2. `dynamicViscosity` holds the dynamic viscosity.
!
! In debug builds it checks that the object is initiated.
! It also checks that the file is open with write permission.
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/Export_test_1.F90)
!
! See also: [[NewtonianFluidModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file to write to
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Display the content of the Newtonian fluid model
!
! This routine prints `msg`, then the content of the model.
! If the object is not initiated, it prints only `IsInitiated: F`.
! Otherwise it also prints the data of the parent class and the
! dynamic viscosity.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1245).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; the standard output if absent
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetdynamicViscosity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Return the dynamic viscosity
!
! Returns:
!   ans : REAL(DFP) - dynamic viscosity of the fluid
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetParam_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetDynamicViscosity(obj) RESULT(ans)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    REAL(DFP) :: ans
    !! dynamic viscosity
  END FUNCTION obj_GetDynamicViscosity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary: Get the parameters of the model
!
! This routine copies the requested parameters out of the model.
! It skips every argument that is absent.
!
! Changes:
!   - 2026-12-21: `dynamicViscosity` is `INTENT(OUT)` (#1258).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetParam_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetDynamicViscosity]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam(obj, dynamicViscosity)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    REAL(DFP), OPTIONAL, INTENT(OUT) :: dynamicViscosity
    !! dynamic viscosity
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetDataSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary: Get the size of the data stored by the model
!
! This routine returns the length of the array that
! [[NewtonianFluidModel_:GetData]] fills.
! The size is always 1, because the model stores only the dynamic
! viscosity.
!
! Returns:
!   ans : INTEGER(I4B) - size of the data, always 1
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetData_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDataSize(obj) RESULT(ans)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    INTEGER(I4B) :: ans
    !! size of the data
  END FUNCTION obj_GetDataSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-26
! summary: Copies the model data into an array
!
! This routine writes the data of the model into `DATA`.
! The model data is one number, the dynamic viscosity.
! The routine puts it in `DATA(1)` and sets `tsize` to 1.
!
! `DATA` must hold at least one entry.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1738).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetData_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetDataSize]],
! [[NewtonianFluidModel_:SetData]]

INTERFACE
  MODULE SUBROUTINE obj_GetData(obj, DATA, tsize)
    CLASS(NewtonianFluidModel_), INTENT(IN) :: obj
    !! the Newtonian fluid model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the dynamic viscosity in `DATA(1)`, SIZE(DATA) >= 1
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `DATA`, always 1
  END SUBROUTINE obj_GetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary: Sets the parameters of the model
!
! This routine sets the dynamic viscosity of the model.
! If `dynamicViscosity` is absent, the model does not change.
!
! It does not initiate the model. Use [[NewtonianFluidModel_:Initiate]]
! for that.
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetParam_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetParam]],
! [[NewtonianFluidModel_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, dynamicViscosity)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    REAL(DFP), OPTIONAL, INTENT(IN) :: dynamicViscosity
    !! dynamic viscosity of the fluid
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-30
! summary: Sets the model data from an array
!
! This routine sets the dynamic viscosity to `DATA(1)`.
! It ignores the other entries of `DATA`.
!
! It does not initiate the model. Use [[NewtonianFluidModel_:Initiate]]
! for that.
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/SetData_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetData]]

INTERFACE
  MODULE SUBROUTINE obj_SetData(obj, DATA)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    REAL(DFP), INTENT(IN) :: DATA(:)
    !! `DATA(1)` is the dynamic viscosity, SIZE(DATA) >= 1
  END SUBROUTINE obj_SetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                       UpdateData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies the current model data into an array
!
! This routine writes the dynamic viscosity of the model into `DATA(1)`
! and returns `tsize = 1`. It does not change the model.
!
! @note
! The model has no data to recompute. This routine copies the data,
! like [[NewtonianFluidModel_:GetData]].
! @endnote
!
! Changes:
!   - 2026-12-21: `tsize` is set to 1. Before, it was left undefined
!     (#1255).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/UpdateData_test_1.F90)
!
! See also: [[NewtonianFluidModel_:GetData]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateData(obj, DATA, tsize)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the dynamic viscosity in `DATA(1)`, SIZE(DATA) >= 1
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `DATA`, always 1
  END SUBROUTINE obj_UpdateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads the model from a toml table
!
! This routine reads the model from `table`, which has these keys.
!
! - `name` (optional): the name of the model. Default
!   `"NewtonianFluidModel"`, a name that
!   [[MaterialFactory:FluidMechanicsModelFactory]] accepts.
! - `dynamicViscosity` (required): the dynamic viscosity.
!
! ```toml
! [fluid.newtonianFluidModel]
! name = "newtonianFluidModel"
! dynamicViscosity = 1.0e-3
! ```
!
! It deallocates `obj` first, so the data of an initiated model is
! replaced. Then it initiates the model with
! [[NewtonianFluidModel_:Initiate]].
!
! A table without `dynamicViscosity` is a user error: a debug build
! raises an error and returns, with `obj` not initiated. A release build
! does not check it; the dynamic viscosity is then 0.
!
! Changes:
!   - 2026-12-21: The routine reads the model. Before, it was a stub
!     that read nothing (#1256).
!
! Examples
!
! - [test 1](|classes|NewtonianFluidModel/examples/ImportFromToml_test_1.F90)
!
! See also: [[AbstractMaterialModel_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(NewtonianFluidModel_), INTENT(INOUT) :: obj
    !! the Newtonian fluid model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the model data
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE NewtonianFluidModel_Class
