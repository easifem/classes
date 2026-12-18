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

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Abstract class for Material Model

MODULE AbstractMaterialModel_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

PUBLIC :: AbstractMaterialModel_
PUBLIC :: AbstractMaterialModelPointer_
PUBLIC :: AbstractMaterialModelDeallocate
PUBLIC :: AbstractMaterialModelDisplay
PUBLIC :: TypeMaterialModelOpt

INTEGER(I4B), PARAMETER :: MAX_MATERIAL_MODEL_NAME_LENGTH = 128

!----------------------------------------------------------------------------
!                                                            MaterialModelOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constants used by the material models
!
! Holds the maximum length of a model name and the names of the known
! models. Use the parameter `TypeMaterialModelOpt` to read them, for
! example `TypeMaterialModelOpt%linearElastic`.

TYPE :: MaterialModelOpt_
  INTEGER(I4B) :: maxNameSize = MAX_MATERIAL_MODEL_NAME_LENGTH
  !! maximum length of a model name, 128
  CHARACTER(18) :: linearElastic = "LINEARELASTICMODEL"
  !! name of the linear elastic model
  CHARACTER(19) :: newtonianFluid = "NEWTONIANFLUIDMODEL"
  !! name of the Newtonian fluid model
END TYPE MaterialModelOpt_

TYPE(MaterialModelOpt_), PARAMETER :: &
  TypeMaterialModelOpt = MaterialModelOpt_()

!----------------------------------------------------------------------------
!                                                   AbstractMaterialModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-02
! summary: Abstract class for modelling the behaviour of materials
!
! This is the parent of all material models. A model keeps its name and
! its initiation status. A child class adds the material data and
! implements the deferred methods `ImportFromToml1`, `GetDataSize`,
! `GetData`, `SetData` and `UpdateData`.
!
! The components are private. Use `GetName`, `SetName`, `isInitiated`
! and `SetIsInitiated` to access them.

TYPE, ABSTRACT :: AbstractMaterialModel_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! initiation status
  CHARACTER(MAX_MATERIAL_MODEL_NAME_LENGTH) :: name = ""
  !! name of the model
  INTEGER(I4B) :: nameSize = 0
  !! length of the name
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display

  ! IO:
  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export

  ! IO:
  ! @TomlMethods
  !TODO: Convert ImportFromToml1 to Deferred
  PROCEDURE(obj_ImportFromToml1), DEFERRED, PUBLIC, PASS(obj) :: &
    ImportFromToml1
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Returns the name
  PROCEDURE, PUBLIC, PASS(obj) :: isInitiated => obj_isInitiated
  !! Returns the init status
  PROCEDURE(obj_GetDataSize), DEFERRED, PUBLIC, PASS(obj) :: GetDataSize
  !! Get size of data
  PROCEDURE(obj_GetData), DEFERRED, PUBLIC, PASS(obj) :: GetData
  !! Get the data

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsInitiated => obj_SetIsInitiated
  !! Set the status of AbstractMaterialModel
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the name of the model
  PROCEDURE(obj_SetData), DEFERRED, PUBLIC, PASS(obj) :: SetData
  !! Set data
  PROCEDURE(obj_UpdateData), DEFERRED, PUBLIC, PASS(obj) :: UpdateData
  !! Get updated data
END TYPE AbstractMaterialModel_

!----------------------------------------------------------------------------
!                                              AbstractMaterialModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a material model
!
! Wraps a pointer to [[AbstractMaterialModel_]]. Use it to build arrays
! of material models of different child types.

TYPE :: AbstractMaterialModelPointer_
  CLASS(AbstractMaterialModel_), POINTER :: ptr => NULL()
  !! pointer to the material model, null by default
END TYPE AbstractMaterialModelPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-30
! summary: Deallocate the data stored in the material model
!
! Clears the name of `obj` and sets its status to not initiated.
! It is also available as `AbstractMaterialModelDeallocate`.
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE AbstractMaterialModelDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE AbstractMaterialModelDeallocate

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary: Import data from an HDF5 file
!
! Placeholder for the child class. This method reads nothing.
! A child class overrides it to read its data from `group` of `hdf5`.
! In debug mode, calling this method raises an error.
!
! See also: [[AbstractMaterialModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to read from
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Export the data into an HDF5 file
!
! Placeholder for the child class. This method writes nothing.
! A child class overrides it to write its data to `group` of `hdf5`.
! In debug mode, calling this method raises an error.
!
! See also: [[AbstractMaterialModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to write to
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Display the content of the material model
!
! Prints `msg`, then the initiation status of `obj`.
! For an initiated model, it also prints the name of the model.
! A child class can extend this method to print more data.
!
! `obj` is `INTENT(IN)`, so a model that is `INTENT(IN)` can be shown.
! The overrides of the child classes are `INTENT(IN)` too.
!
! Changes:
!   - 2026-12-14: prints the name that `SetName` set, as `GetName`.
!   - 2026-12-18: `obj` is `INTENT(IN)`, also in the children (#1245).
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/Display_test_1.F90)
! - [test 2](|classes|AbstractMaterialModel/examples/Display_test_2.F90)
!   Display of an `INTENT(IN)` model

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

INTERFACE AbstractMaterialModelDisplay
  MODULE PROCEDURE obj_Display
END INTERFACE AbstractMaterialModelDisplay

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the material model from a toml table
!
! Deferred method. A child class reads its data from `table`
! and initiates `obj`.
!
! See also: [[AbstractMaterialModel_:ImportFromToml2]]

ABSTRACT INTERFACE
  SUBROUTINE obj_ImportFromToml1(obj, table)
    IMPORT :: AbstractMaterialModel_, toml_table
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the data
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the material model from a toml file
!
! Reads a toml file and finds the table named `tomlName`.
! Then it passes this table to `ImportFromToml1` of the child class.
!
! Give the file either as the open file `afile` or as its name
! `filename`.
!
! If `printToml` is true, the routine prints the table it reads.
!
! Changes:
!   - 2026-12-18: `printToml` prints the table (#1245).
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/ImportFromToml_test_1.F90)
!
! See also: [[AbstractMaterialModel_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the data
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, as an open text file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table; default false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetIsInitiated@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Set the initiation status of the material model
!
! Sets the initiation status of `obj` to `VALUE`.
! A child class calls this with `.TRUE.` at the end of its
! initiation. This makes `isInitiated` return `.TRUE.`.
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/SetIsInitiated_test_1.F90)
!
! See also: [[AbstractMaterialModel_:isInitiated]]

INTERFACE
  MODULE SUBROUTINE obj_SetIsInitiated(obj, VALUE)
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    LOGICAL(LGT), INTENT(IN) :: VALUE
    !! new initiation status
  END SUBROUTINE obj_SetIsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Set the name of material model
!
! Sets the name of `obj` to `VALUE`.
! `GetName` then returns `VALUE`, with the same length.
!
! @note
! The length of `VALUE` must not exceed the maximum name length,
! `MAX_MATERIAL_MODEL_NAME_LENGTH`. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/SetName_test_1.F90)
!
! See also: [[AbstractMaterialModel_:GetName]]

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, VALUE)
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    CHARACTER(*), INTENT(IN) :: VALUE
    !! new name
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Set data
!
! Deferred method. A child class stores the values of `DATA` as the
! material data of `obj`.
! The child class decides the layout of `DATA`.
!
! See also: [[AbstractMaterialModel_:GetData]]

ABSTRACT INTERFACE
  SUBROUTINE obj_SetData(obj, DATA)
    IMPORT :: AbstractMaterialModel_, DFP
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    REAL(DFP), INTENT(IN) :: DATA(:)
    !! new material data
  END SUBROUTINE obj_SetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                       UpdateData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Update data
!
! Deferred method. A child class recomputes its material data.
! It writes the updated data in `DATA` and returns the number of
! values written in `tsize`.
! The child class decides the layout and the meaning of the data.
!
! See also: [[AbstractMaterialModel_:SetData]]

ABSTRACT INTERFACE
  SUBROUTINE obj_UpdateData(obj, DATA, tsize)
    IMPORT :: AbstractMaterialModel_, DFP, I4B
    CLASS(AbstractMaterialModel_), INTENT(INOUT) :: obj
    !! material model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the updated data
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `DATA`
  END SUBROUTINE obj_UpdateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Get the name of model
!
! Returns the name of `obj`.
! The result has the length of the name, with no padding blanks.
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/SetName_test_1.F90)
!   shows `GetName` after `SetName`
!
! See also: [[AbstractMaterialModel_:SetName]]

INTERFACE
  MODULE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the model
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                      isInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns the init status of obj
!
! Returns `.TRUE.` after `SetIsInitiated` sets the status to `.TRUE.`.
! Returns `.FALSE.` for a new model.
!
! Examples
!
! - [test 1](|classes|AbstractMaterialModel/examples/SetIsInitiated_test_1.F90)
!
! See also: [[AbstractMaterialModel_:SetIsInitiated]]

INTERFACE
  MODULE FUNCTION obj_isInitiated(obj) RESULT(ans)
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    LOGICAL(LGT) :: ans
    !! initiation status
  END FUNCTION obj_isInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetDataSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Get the size of data needed by obj
!
! Deferred method. A child class returns the number of values that
! `GetData` writes for `obj`.
!
! See also: [[AbstractMaterialModel_:GetData]]

ABSTRACT INTERFACE
  FUNCTION obj_GetDataSize(obj) RESULT(ans)
    IMPORT :: AbstractMaterialModel_, I4B
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    INTEGER(I4B) :: ans
    !! number of values in the material data
  END FUNCTION obj_GetDataSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Get the data from the model
!
! Deferred method. A child class copies its material data into `DATA`
! and returns the number of values written in `tsize`.
! The child class decides the layout of the data.
!
! @note
! `DATA` must be large enough. Use `GetDataSize` to find the size.
! @endnote
!
! The routine only reads `obj`.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1738).
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetData_test_2.F90)
!   a model given as `INTENT(IN)`
!
! See also: [[AbstractMaterialModel_:GetDataSize]]

ABSTRACT INTERFACE
  SUBROUTINE obj_GetData(obj, DATA, tsize)
    IMPORT :: AbstractMaterialModel_, DFP, I4B
    CLASS(AbstractMaterialModel_), INTENT(IN) :: obj
    !! material model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the material data
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `DATA`
  END SUBROUTINE obj_GetData
END INTERFACE

END MODULE AbstractMaterialModel_Class
