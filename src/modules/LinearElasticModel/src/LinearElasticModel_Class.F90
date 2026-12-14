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
! date: 2021-08-27
! summary: Linear elastic material model for solids
!
! This module defines `LinearElasticModel_`, the model of a linear
! elastic solid. It stores the elastic constants, the elastic tensor
! `C` and its inverse `invC`.
!
! The model supports isotropic and anisotropic materials. It also
! supports the plane-stress and plane-strain cases.
!
! The module re-exports `TypeElasticityOpt`, the `Get_*_C_InvC`
! routines and the `GetYoungsModulus`, `GetShearModulus` and
! `GetElasticParam` utilities.

MODULE LinearElasticModel_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE LinearElasticModelUtility, ONLY: GetShearModulus
USE LinearElasticModelUtility, ONLY: GetYoungsModulus
USE LinearElasticModelUtility, ONLY: GetElasticParam
USE LinearElasticModelUtility, ONLY: Get_PlaneStress_C_InvC
USE LinearElasticModelUtility, ONLY: Get_PlaneStrain_C_InvC
USE LinearElasticModelUtility, ONLY: Get_3D_C_InvC
USE ElasticityOpt_Class, ONLY: ElasticityOpt_, TypeElasticityOpt
USE BaseType, ONLY: math => TypeMathOpt

IMPLICIT NONE

PRIVATE

PUBLIC :: LinearElasticModel_
PUBLIC :: TypeLinearElasticModel
PUBLIC :: LinearElasticModelPointer_
PUBLIC :: LinearElasticModelInitiate
! TypeElasticityOpt is defined in ElasticityOpt_Class
PUBLIC :: TypeElasticityOpt
! Following methods are coming from LinearElasticModelUtility module
PUBLIC :: Get_PlaneStress_C_InvC
PUBLIC :: Get_PlaneStrain_C_InvC
PUBLIC :: Get_3D_C_InvC
PUBLIC :: GetYoungsModulus
PUBLIC :: GetShearModulus
PUBLIC :: GetElasticParam

!----------------------------------------------------------------------------
!                                                       LinearElasticModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Linear elastic material model for solids
!
! `LinearElasticModel_` extends `AbstractSolidMechanicsModel_`. It
! stores the elasticity type, the elastic constants and the elastic
! tensor `C` with its inverse `invC`.
!
! `C` and `invC` are always stored as 6-by-6 arrays. The first `nc`
! rows and columns hold the active part. Here `nc` is 6 in 3D and 3 in
! the plane-stress and plane-strain cases.
!
! An isotropic model fills the constants `nu`, `G`, `E` and `lambda`.
! For other types they stay zero.
!
! Create an object with `Initiate` or `ImportFromToml`. Release it with
! `Deallocate`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Initiate_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/Initiate_test_2.F90)
! - [test 3](|classes|LinearElasticModel/examples/Initiate_test_3.F90)
!
! See also: [[AbstractSolidMechanicsModel_]]

TYPE, EXTENDS(AbstractSolidMechanicsModel_) :: LinearElasticModel_
  PRIVATE
  INTEGER(I4B) :: elasticityType = 0
  !! elasticity type, a value of `TypeElasticityOpt`
  INTEGER(I4B) :: nc = 6
  !! active size of `C` and `invC`
  !! it is 3 for plane stress and plane strain, and 6 otherwise
  REAL(DFP) :: nu = 0.0_DFP
  !! Poisson ratio
  REAL(DFP) :: G = 0.0_DFP
  !! shear modulus
  REAL(DFP) :: E = 0.0_DFP
  !! Young's modulus
  REAL(DFP) :: lambda = 0.0_DFP
  !! first Lame parameter
  REAL(DFP) :: C(6, 6) = 0.0_DFP
  !! elastic tensor, the block `C(1:nc, 1:nc)` is active
  REAL(DFP) :: invC(6, 6) = 0.0_DFP
  !! inverse of the elastic tensor, the block `invC(1:nc, 1:nc)` is active
  REAL(DFP) :: stiffnessPower = 0.0_DFP
  !! power of the stiffness, used by moving mesh methods based on elasticity

CONTAINS
  ! CONSTRUCTOR:
  ! @ConstructorMethods

  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the model from its elastic constants or tensors
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data and reset the model
  FINAL :: obj_FINAL

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the model

  ! IO:
  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Initiate the model from an HDF5 file, not yet implemented
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the model to an HDF5 file

  ! IO:
  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate the model from a toml table

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  !! Get the elastic constants and tensors
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => obj_GetElasticityType
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  PROCEDURE, PUBLIC, PASS(obj) :: GetDataSize => obj_GetDataSize
  !! Get size of data
  PROCEDURE, PUBLIC, PASS(obj) :: GetData => obj_GetData
  !! Get the data

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  PROCEDURE, PUBLIC, PASS(obj) :: SetData => obj_SetData
  !! Set data
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateData => obj_UpdateData
  !! Get updated data
END TYPE LinearElasticModel_

TYPE(LinearElasticModel_), PARAMETER :: TypeLinearElasticModel = &
                                        LinearElasticModel_()
!! a constant `LinearElasticModel_` with default component values

!----------------------------------------------------------------------------
!                                                   LinearElasticModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of `LinearElasticModel_`
!
! Use this type to build arrays of pointers to linear elastic models.

TYPE :: LinearElasticModelPointer_
  CLASS(LinearElasticModel_), POINTER :: ptr => NULL()
  !! pointer to a linear elastic model
END TYPE LinearElasticModelPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Initiates the linear elastic model
!
! This routine first deallocates `obj`, so you can call it on a used
! object. It then sets the model from the arguments.
!
! For an isotropic model, give at least two of `poissonRatio`,
! `youngsModulus`, `shearModulus` and `lambda`. The routine computes
! the other constants, `C` and `invC`. It ignores the arguments `C`
! and `invC`.
!
! For any other elasticity type, give `C` and `invC`. The routine
! copies their first `nc` rows and columns. The elastic constants are
! not used and stay zero.
!
! Here `nc` is 3 if `isPlaneStress` or `isPlaneStrain` is true. Otherwise
! `nc` is 6.
!
! @note
! Use a value of `TypeElasticityOpt` for `elasticityType`, for example
! `TypeElasticityOpt%isotropic`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Initiate_test_1.F90)
!   isotropic 3D model
! - [test 2](|classes|LinearElasticModel/examples/Initiate_test_2.F90)
!   isotropic plane-stress and plane-strain models
! - [test 3](|classes|LinearElasticModel/examples/Initiate_test_3.F90)
!   anisotropic model from given `C` and `invC`
!
! See also: [[LinearElasticModel_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, elasticityType, isPlaneStrain, isPlaneStress, poissonRatio, &
    youngsModulus, shearModulus, lambda, C, invC, stiffnessPower)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    INTEGER(I4B), INTENT(IN) :: elasticityType
    !! elasticity type, a value of `TypeElasticityOpt`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPlaneStress
    !! if true, the model is for plane stress
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPlaneStrain
    !! if true, the model is for plane strain
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    !! Poisson ratio, used by isotropic models
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    !! Young's modulus, used by isotropic models
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    !! shear modulus, used by isotropic models
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter, used by isotropic models
    REAL(DFP), OPTIONAL, INTENT(IN) :: C(:, :)
    !! elastic tensor for non-isotropic types.
    !! At least 3-by-3 for plane stress and plane strain.
    !! Otherwise at least 6-by-6.
    REAL(DFP), OPTIONAL, INTENT(IN) :: invC(:, :)
    !! inverse of the elastic tensor for non-isotropic types.
    !! At least 3-by-3 for plane stress and plane strain.
    !! Otherwise at least 6-by-6.
    REAL(DFP), OPTIONAL, INTENT(IN) :: stiffnessPower
    !! power of the stiffness, default is 0
  END SUBROUTINE obj_Initiate
END INTERFACE

INTERFACE LinearElasticModelInitiate
  MODULE PROCEDURE obj_Initiate
END INTERFACE LinearElasticModelInitiate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Deallocates the data of the model
!
! This routine resets `obj` to its empty state. It sets the elasticity
! type to -1 and all constants, `C` and `invC` to zero. It sets `nc` to
! 6. It also deallocates the data of the parent class.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Deallocate_test_1.F90)
!
! See also: [[LinearElasticModel_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Finalizer of the model
!
! Fortran calls this routine when an object goes out of scope. It
! calls `Deallocate`.
!
! See also: [[LinearElasticModel_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Initiates the linear elastic model from an HDF5 file
!
! This routine is not yet implemented. It does nothing to `obj`.
! In a debug build it raises an error.
!
! @note
! To read a model from a file, use [[LinearElasticModel_:ImportFromToml1]].
! @endnote
!
! See also: [[LinearElasticModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the model
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Exports the linear elastic model to an HDF5 file
!
! This routine writes the model as datasets inside `group`. The
! datasets are:
!
! - `name`, `elasticityType`, `isPlaneStrain` and `isPlaneStress`,
! - `c` and `invC`, both as 6-by-6 arrays,
! - `stiffnessPower`,
! - `poissonRatio`, `youngsModulus`, `shearModulus` and `lambda`, for an
!   isotropic model.
!
! @note
! The file must be open with write permission. The model must be
! initiated. A debug build checks both.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Export_test_1.F90)
!
! See also: [[LinearElasticModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays the content of the linear elastic model
!
! This routine prints `msg`, then whether the model is initiated. If
! the model is not initiated, it stops there.
!
! Otherwise it prints the elasticity type, the plane-stress and
! plane-strain flags and `stiffnessPower`. For an isotropic model it
! also prints the Poisson ratio, shear modulus, Young's modulus and
! lambda. It ends with the tangent matrix `C` and the compliance matrix
! `invC`, both of size `nc`-by-`nc`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output, default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initiates the linear elastic model from a toml table
!
! This routine reads the keys below from `table` and calls `Initiate`.
! A missing key gets its default value.
!
! - `elasticityType`, a string such as `"ISO"` or `"ANISO"`. The
!   default is isotropic.
! - `isPlaneStrain` and `isPlaneStress`, both `false` by default.
! - `poissonRatio`, 0.33 by default.
! - `youngsModulus`, 3.0E+6 by default.
! - `stiffnessPower`, 0 by default.
! - `c` and `invC`, as nested arrays. The default is the 6-by-6
!   identity.
!
! The routine does not read `shearModulus` and `lambda`. It also
! ignores the key `name`.
!
! @note
! An isotropic model uses `poissonRatio` and `youngsModulus`. Other
! types use `c` and `invC`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/ImportFromToml_test_1.F90)
!
! See also: [[LinearElasticModel_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys of the model
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-25
! summary: Gets the elastic constants and tensors of the model
!
! This routine returns the stored values of the model. Every output is
! optional, so ask for what you need.
!
! `C` and `invC` receive the first `nc` rows and columns of the stored
! tensors. They must be at least `nc`-by-`nc`. The arguments `nrowC`,
! `ncolC`, `nrowInvC` and `ncolInvC` return `nc`.
!
! @note
! The constants are zero for a model that is not isotropic.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio
    !! Poisson ratio
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: shearModulus
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: stiffnessPower
    !! power of the stiffness
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tensor, at least `nc`-by-`nc`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! inverse of the elastic tensor, at least `nc`-by-`nc`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC, ncolC, nrowInvC, ncolInvC
    !! number of rows and columns of the data written in `C` and `invC`
  END SUBROUTINE obj_GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Gets the stored values of the model
!
! This routine returns the stored values of the model. Every output is
! optional, so ask for what you need.
!
! `C` and `invC` receive the leading `nc`-by-`nc` block of the stored
! tensors. They must be at least that large. Ask for `nc` to get its value.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetParam_test_1.F90)
!   uses `GetParam` to read back the values set by `SetParam`.
!
! See also: [[obj_SetParam]], [[obj_GetElasticParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, elasticityType, nu, G, youngsModulus, lambda, C, invC, &
    stiffnessPower, nc)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elasticityType
    !! elasticity type, see `TypeElasticityOpt`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: nu
    !! Poisson ratio
    REAL(DFP), OPTIONAL, INTENT(OUT) :: G
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(OUT) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tensor, at least `nc`-by-`nc`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! inverse of the elastic tensor, at least `nc`-by-`nc`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: stiffnessPower
    !! power of the stiffness
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nc
    !! size of the stored `C` and `invC`
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gets the elastic tensor of the model
!
! This routine copies the stored elastic tensor into the argument `C`.
! It returns the size of the tensor in `nrow` and `ncol`.
!
! This routine writes the leading `nrow`-by-`ncol` block of `C`. The rest
! of `C` stays as it was.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetC_test_1.F90)
!
! See also: [[obj_GetInvC]], [[obj_GetElasticParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! receives the elastic tensor, at least `nrow`-by-`ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `C`
  END SUBROUTINE obj_GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetInvC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gets the inverse of the elastic tensor of the model
!
! This routine copies the stored inverse `invC` of the elastic tensor
! into `invC`. It returns the size `nc` of the tensor in `nrow` and `ncol`.
!
! This routine writes the leading `nrow`-by-`ncol` block of `invC`. The
! rest of `invC` stays as it was.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInvC_test_1.F90)
!
! See also: [[obj_GetC]], [[obj_GetElasticParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! receives the inverse tensor, at least `nrow`-by-`ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `invC`
  END SUBROUTINE obj_GetInvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElasticityType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the elasticity type of the model
!
! The type is one of the values of `TypeElasticityOpt`, for example
! `TypeElasticityOpt%isotropic`.
!
! Returns:
!   ans : INTEGER(I4B) - elasticity type
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticityType_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetElasticityType(obj) RESULT(Ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    INTEGER(I4B) :: ans
    !! elasticity type
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetDataSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Returns the number of values in the model data vector
!
! This function returns the size of the vector used by [[obj_GetData]]
! and [[obj_SetData]]. The size depends on the elasticity type.
!
! - Isotropic: 2.
! - Transversely isotropic: 5.
! - Orthotropic: 9.
! - Anisotropic: 21.
!
! For any other type, it returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - number of values in the data vector
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetDataSize_test_1.F90)
!
! See also: [[obj_GetData]], [[obj_SetData]]

INTERFACE
  MODULE FUNCTION obj_GetDataSize(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! the linear elastic model
    INTEGER(I4B) :: ans
    !! size of the data vector
  END FUNCTION obj_GetDataSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Copies the model data into a real vector
!
! This routine writes the model data into `DATA` and returns the number of
! values written in `tsize`. The layout of `DATA` depends on the
! elasticity type.
!
! - Isotropic: 2 values, `lambda` and `G`.
! - Anisotropic: 21 values, the lower triangle of `C` stored column by
!   column.
! - Transversely isotropic: 5 values, `C(1,1)`, `C(3,3)`, `C(5,5)`,
!   `C(1,2)` and `C(1,3)`.
! - Orthotropic: 9 values, `C(1,1)` to `C(6,6)` on the diagonal, then
!   `C(1,2)`, `C(2,3)` and `C(1,3)`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetData_test_1.F90)
!
! See also: [[obj_SetData]], [[obj_GetDataSize]], [[obj_UpdateData]]

INTERFACE
  MODULE SUBROUTINE obj_GetData(obj, DATA, tsize)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the data, `SIZE(DATA)` at least `obj%GetDataSize()`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `DATA`
  END SUBROUTINE obj_GetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Sets the stored values of the model
!
! This routine stores the arguments that are present. It leaves the other
! values unchanged.
!
! It does not check the values and does not compute any other value. For
! example, setting `youngsModulus` does not update `lambda` or `C`.
!
! `C` and `invC` store their leading `nc`-by-`nc` block. If `nc` is present
! in the same call, the new `nc` is used. Otherwise the stored `nc` is used.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetParam_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, elasticityType, nu, G, youngsModulus, lambda, C, invC, &
    stiffnessPower, nc)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elasticityType
    !! elasticity type, see `TypeElasticityOpt`
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: C(6, 6)
    !! elastic tensor, only the leading `nc`-by-`nc` block is stored
    REAL(DFP), OPTIONAL, INTENT(IN) :: invC(6, 6)
    !! inverse of the elastic tensor, only the leading `nc`-by-`nc`
    !! block is stored
    REAL(DFP), OPTIONAL, INTENT(IN) :: stiffnessPower
    !! power of the stiffness
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nc
    !! size of the stored `C` and `invC`
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Sets the model data from a real vector
!
! This routine reads the model data from `DATA`. The layout of `DATA`
! depends on the elasticity type. It is the same layout that [[obj_GetData]]
! writes.
!
! - Isotropic: `DATA(1)` is `lambda` and `DATA(2)` is `G`.
! - Anisotropic: 21 values, the lower triangle of `C` stored column by
!   column. The upper triangle is filled by symmetry.
! - Transversely isotropic: 5 values, `C(1,1)`, `C(3,3)`, `C(5,5)`,
!   `C(1,2)` and `C(1,3)`. The other entries of `C` follow from them.
! - Orthotropic: 9 values, `C(1,1)` to `C(6,6)` on the diagonal, then
!   `C(1,2)`, `C(2,3)` and `C(1,3)`.
!
! @note
! This routine changes only `lambda` and `G` for an isotropic model. It
! changes only `C` for the other types. It does not update `invC`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetData_test_1.F90)
!
! See also: [[obj_GetData]], [[obj_GetDataSize]]

INTERFACE
  MODULE SUBROUTINE obj_SetData(obj, DATA)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    REAL(DFP), INTENT(IN) :: DATA(:)
    !! the data, `SIZE(DATA)` at least `obj%GetDataSize()`
  END SUBROUTINE obj_SetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                       UpdateData@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-30
! summary:  Copies the model data into a real vector
!
! This routine writes the model data into `DATA` and returns the number of
! values written in `tsize`. It does the same as `GetData`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/UpdateData_test_1.F90)
!
! See also: [[obj_GetData]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateData(obj, DATA, tsize)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! the linear elastic model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! receives the data, `SIZE(DATA)` at least `obj%GetDataSize()`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `DATA`
  END SUBROUTINE obj_UpdateData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LinearElasticModel_Class
