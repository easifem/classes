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
! date: 2026-11-25
! summary: Linear elastic model of infinitesimal strain
!
! [[LinearElasticModel_]] is the linear elastic model of the
! infinitesimal strain contract. Its stress is
!
! $$ \sigma = \sigma_0 + C (\varepsilon - \varepsilon_0) $$
!
! with the constant elastic tangent `C`. It serves as an elastic model of
! a material and as the elastic part of an elastoplastic model
! ([[AbstractAdditiveElastoPlasticModel_]]).
!
! The option `elasticity` sets the symmetry of `C`. The constants refer
! to the global axes x, y and z, so the user rotates them to these axes
! first. The Voigt order is xx, yy, zz, xy, yz, xz, with engineering shear
! strain. The Poisson's ratio `nu_ij` is `-eps_j / eps_i` under a stress
! along the axis i alone, so `nu_ij / E_i = nu_ji / E_j`.
!
! - `isotropic` (default): the inputs `youngsModulus`, `poissonRatio`,
!   `bulkModulus`, `shearModulus` and `lambda` have one value each. The
!   first two that the material gives define `props`, which is
!   `[bulkModulus, shearModulus]`.
! - `orthotropic`: the inputs `youngsModulus` `[E_x, E_y, E_z]`,
!   `poissonRatio` `[nu_xy, nu_xz, nu_yz]` and `shearModulus`
!   `[G_xy, G_xz, G_yz]` have three values each. `props` holds the nine
!   values in this order.
! - `transverselyIsotropic`: the option `symmetryAxis` (`"x"`, `"y"` or
!   `"z"`) is the normal `n` of the plane of isotropy `p`. The inputs are
!   `youngsModulus` `[E_p, E_n]`, `poissonRatio` `[nu_p, nu_pn]` and
!   `shearModulus` `G_pn`. `nu_p` acts in the plane, and `nu_pn` gives
!   the strain along `n` under a stress in the plane. The shear modulus in
!   the plane is `E_p / (2 (1 + nu_p))`. `props` holds the five values.
! - `anisotropic`: the input `stiffness` is the 6x6 tangent `C` (36
!   values). `props` holds its upper triangle row by row, 21 values; the
!   lower triangle is not read, and `C` is its symmetric completion.
!
! The material must give every input of the last three types. An input
! of several values needs a property of the material with the same
! number of values. It is a Vector function (`numReturns = 2` for two
! values), or a Matrix function with `returnShape = [6, 6]` for
! `stiffness`. The reference bulk and shear modulus of these types are
! the Voigt averages of `C`.
!
!```toml
! [model]
! name = "linearElastic"
! elasticity = "transverselyIsotropic"
! symmetryAxis = "z"
! youngsModulusName = "E"
! poissonRatioName = "nu"
! shearModulusName = "G"
!
! # the property E of the material: E_p and E_n
! [material.E]
! returnType = "Vector"
! numReturns = 2
! argType = "Constant"
! value = [2.0e4, 1.0e4]
!```
!
! Changes:
!   - 2026-11-25: reworked from the linear elastic model of Vikas Sharma
!     (2021-08-27). It is now a model of the infinitesimal strain
!     contract, and its parameters are `props`. It stores no `E`, `nu`,
!     `C` or `invC`. It has no constructor, `GetParam`, `SetParam`, HDF5
!     methods or toml keys of values, and it does not export the routines
!     of [[LinearElasticModelUtility]].
!   - 2026-11-26: orthotropic, transversely isotropic and anisotropic
!     elasticity, with the options `elasticity` and `symmetryAxis` and
!     inputs of several values. `IsotropicElasticTangent` and
!     `IsotropicElasticCompliance` are no longer public; use
!     `GetElasticTangent` and `GetElasticCompliance` with `[K, G]`.
!   - 2026-12-21: `Export` and `Import` to an HDF5 file, also for
!     `LinearPoroElasticModel_`, easifem/classes#1293

MODULE LinearElasticModel_Class
USE AbstractInfinitesimalStrainElasticModel_Class, ONLY: &
  AbstractInfinitesimalStrainElasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table

IMPLICIT NONE
PRIVATE

PUBLIC :: LinearElasticModel_
PUBLIC :: LinearElasticModelPointer_
PUBLIC :: BulkShearFromInput

INTEGER(I4B), PARAMETER :: anisoRow(21) = [1, 1, 1, 1, 1, 1, 2, 2, 2, 2, &
                                           2, 3, 3, 3, 3, 4, 4, 4, 5, 5, 6]
!! row in the 6x6 tangent of each parameter of anisotropic elasticity
INTEGER(I4B), PARAMETER :: anisoCol(21) = [1, 2, 3, 4, 5, 6, 2, 3, 4, 5, &
                                           6, 3, 4, 5, 6, 4, 5, 6, 5, 6, 6]
!! column in the 6x6 tangent of each parameter of anisotropic elasticity

!----------------------------------------------------------------------------
!                                                         LinearElasticModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Linear elastic model of infinitesimal strain

TYPE, EXTENDS(AbstractInfinitesimalStrainElasticModel_) :: LinearElasticModel_
  PRIVATE
  INTEGER(I4B) :: elasticityType = TypeElasticityOpt%isotropic
  !! symmetry of the elastic tangent, a code of `TypeElasticityOpt`
  INTEGER(I4B) :: symmetryAxis = 0
  !! axis normal to the plane of isotropy: 1 (x), 2 (y) or 3 (z), and 0
  !! if not set

CONTAINS

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the model to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Read the model from an HDF5 file

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetElasticParam => obj_SetElasticParam
  !! Set the parameters from Young's modulus and Poisson's ratio
  PROCEDURE, PUBLIC, PASS(obj) :: SetBulkShearModulus => &
    obj_SetBulkShearModulus
  !! Set the parameters from the bulk and shear modulus
  PROCEDURE, PUBLIC, PASS(obj) :: SetElasticityType => &
    obj_SetElasticityType
  !! Set the elasticity type and the axis of symmetry

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportOptionFromToml => &
    obj_ImportOptionFromToml
  !! Import the options `elasticity` and `symmetryAxis`

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProps => obj_GetTotalProps
  !! Number of parameters of the elasticity type
  PROCEDURE, PUBLIC, PASS(obj) :: GetPropName => obj_GetPropName
  !! Name of a parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputs => obj_GetTotalInputs
  !! Number of inputs of the elasticity type
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputSize => obj_GetInputSize
  !! Number of values of an input
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputName => obj_GetInputName
  !! Name of an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputRequired => obj_IsInputRequired
  !! True for every input of a type other than isotropic
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputUsed => obj_IsInputUsed
  !! True if the model reads a given input
  PROCEDURE, PUBLIC, PASS(obj) :: PropsFromInput => obj_PropsFromInput
  !! Parameters from the values of the inputs
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateModel => obj_ValidateModel
  !! Check the elasticity type and the axis of symmetry
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Stress update and tangent
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  !! Elastic parameters of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  !! Elastic tangent of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  !! Elastic compliance of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => &
    obj_GetElasticityType
  !! Elasticity type

  ! @TangentMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    obj_GetReferenceElasticParam
  !! Reference bulk and shear modulus of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => &
    obj_GetElasticTangent
  !! Elastic tangent of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticCompliance => &
    obj_GetElasticCompliance
  !! Elastic compliance of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateProps => obj_ValidateProps
  !! Check the parameters of a point
END TYPE LinearElasticModel_

!----------------------------------------------------------------------------
!                                                  LinearElasticModelPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Pointer to a linear elastic model

TYPE :: LinearElasticModelPointer_
  CLASS(LinearElasticModel_), POINTER :: ptr => NULL()
  !! pointer to the model
END TYPE LinearElasticModelPointer_

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Write the model to an HDF5 file
!
! Writes these datasets under `group`:
!
! - `StringR0/name`: the name of the model, if it has one,
! - `StringR0/elasticity`: `ISO`, `ORTHO`, `TRANS` or `ANISO`,
! - `StringR0/<input>Name`: the name of the property of the material for
!   each input that has one, for example `StringR0/youngsModulusName`,
! - `IntR0/symmetryAxis`,
! - `BoolR0/isInitiated`, `BoolR0/isPlaneStress`, `BoolR0/isPlaneStrain`,
! - `RealR1/defaultProps`: the default parameters, if they are set.
!
! `LinearPoroElasticModel_` inherits this method.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Export_test_1.F90)
!
! See also: [[LinearElasticModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Read the model from an HDF5 file
!
! Reads the datasets that [[LinearElasticModel_:Export]] wrote under
! `group`. It deallocates `obj` first, so the old data are replaced.
!
! `LinearPoroElasticModel_` inherits this method.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Export_test_1.F90)
!
! See also: [[LinearElasticModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetElasticParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameters from Young's modulus and Poisson's ratio
!
! Converts the two constants to the bulk and shear modulus and calls
! [[obj_SetBulkShearModulus]]:
!
! $$ K = \frac{E}{3 (1 - 2 \nu)}, \quad G = \frac{E}{2 (1 + \nu)} $$
!
! The model must be isotropic.
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetElasticParam_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/SetElasticParam_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetElasticParam(obj, youngsModulus, poissonRatio)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model, isotropic
    REAL(DFP), INTENT(IN) :: youngsModulus
    !! Young's modulus, positive
    REAL(DFP), INTENT(IN) :: poissonRatio
    !! Poisson's ratio, in (-1, 0.5)
  END SUBROUTINE obj_SetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetBulkShearModulus@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameters from the bulk and shear modulus
!
! Writes `[bulkModulus, shearModulus]` to the default parameters and marks
! the model as initiated. The model must be isotropic, which a Debug
! build checks.
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetBulkShearModulus_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetBulkShearModulus(obj, bulkModulus, shearModulus)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model, isotropic
    REAL(DFP), INTENT(IN) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(IN) :: shearModulus
    !! shear modulus
  END SUBROUTINE obj_SetBulkShearModulus
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetElasticityType@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Set the elasticity type and the axis of symmetry
!
! `elasticityType` is a code of `TypeElasticityOpt`: `isotropic`,
! `orthotropic`, `transIsotropic` or `anisotropic`. `symmetryAxis` is the
! axis normal to the plane of isotropy of transverse isotropy: 1 (x),
! 2 (y) or 3 (z). The other types do not read it. A change of the type
! sets the default parameters to zeros of the new size.
! [[obj_ValidateModel]] reports an unknown type and a missing axis.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetElasticityType_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/SetElasticityType_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetElasticityType(obj, elasticityType, &
                                          symmetryAxis)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: elasticityType
    !! elasticity type, a code of `TypeElasticityOpt`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetryAxis
    !! normal of the plane of isotropy, 1 to 3; default 0 (not set)
  END SUBROUTINE obj_SetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                            ImportOptionFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Import the options elasticity and symmetryAxis
!
! The key `elasticity` is `isotropic` (default), `orthotropic`,
! `transverselyIsotropic` or `anisotropic`, in any case. The key
! `symmetryAxis` is `"x"`, `"y"` or `"z"`. The values go to
! [[obj_SetElasticityType]]. An unknown name gives an unknown type, which
! [[obj_ValidateModel]] reports.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/ImportOptionFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportOptionFromToml(obj, table)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! table of the model
  END SUBROUTINE obj_ImportOptionFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of parameters of the elasticity type
!
! 2 (isotropic), 9 (orthotropic), 5 (transversely isotropic), 21
! (anisotropic), and 0 for an unknown type.
!
! Changes:
!   - 2026-11-26: the number depends on the elasticity type.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetTotalProps_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetTotalProps_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalProps(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of parameters
  END FUNCTION obj_GetTotalProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetPropName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a parameter
!
! - isotropic: `bulkModulus` (1) and `shearModulus` (2);
! - orthotropic: `youngsModulusX`, `youngsModulusY`, `youngsModulusZ`,
!   `poissonRatioXY`, `poissonRatioXZ`, `poissonRatioYZ`,
!   `shearModulusXY`, `shearModulusXZ`, `shearModulusYZ`;
! - transversely isotropic: `youngsModulusPlane`, `youngsModulusNormal`,
!   `poissonRatioPlane`, `poissonRatioPlaneNormal`,
!   `shearModulusPlaneNormal`;
! - anisotropic: `stiffness11`, `stiffness12`, ..., `stiffness16`,
!   `stiffness22`, ..., `stiffness66`.
!
! An index out of range gives an empty string.
!
! Changes:
!   - 2026-11-26: names of the orthotropic, transversely isotropic and
!     anisotropic parameters.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPropName_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetPropName_test_2.F90)

INTERFACE
  MODULE FUNCTION obj_GetPropName(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the parameter
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the parameter
  END FUNCTION obj_GetPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalInputs@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of inputs of the elasticity type
!
! It returns 5 for isotropic elasticity. It returns 3 for orthotropic
! and transversely isotropic elasticity, and 1 for anisotropic
! elasticity. It returns 0 for an unknown type.
!
! Changes:
!   - 2026-11-26: the number depends on the elasticity type.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetTotalInputs_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetTotalInputs_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInputs(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of inputs
  END FUNCTION obj_GetTotalInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of an input
!
! Each isotropic input has 1 value and each orthotropic input 3. The
! transversely isotropic inputs have 2, 2 and 1, and `stiffness` has 36.
! An index out of range gives 0.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInputSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetInputSize(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalInputs
    INTEGER(I4B) :: ans
    !! number of values of the input
  END FUNCTION obj_GetInputSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an input
!
! - isotropic: `youngsModulus` (1), `poissonRatio` (2), `bulkModulus`
!   (3), `shearModulus` (4) and `lambda` (5), the order of
!   [[BulkShearFromInput]];
! - orthotropic and transversely isotropic: `youngsModulus` (1),
!   `poissonRatio` (2) and `shearModulus` (3);
! - anisotropic: `stiffness` (1).
!
! An index out of range gives an empty string.
!
! Changes:
!   - 2026-11-26: names of the inputs of the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInputName_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetInputName_test_2.F90)

INTERFACE
  MODULE FUNCTION obj_GetInputName(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  IsInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: True for every input of a type other than isotropic
!
! An isotropic material gives any two of the five constants, so the
! model needs no single isotropic input. The other types need all their
! inputs.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/IsInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputRequired(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    LOGICAL(LGT) :: ans
    !! true if the material must give the input
  END FUNCTION obj_IsInputRequired
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsInputUsed@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model reads a given input
!
! For isotropic elasticity, it returns true for the first two given
! inputs. [[BulkShearFromInput]] reads the first two given elastic
! constants and no other, so a third given constant has no effect. The
! other types read every given input.
!
! Changes:
!   - 2026-11-26: the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/IsInputUsed_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/IsInputUsed_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputUsed(obj, indx, isGiven) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the inputs that the material gives, size GetTotalInputs
    LOGICAL(LGT) :: ans
    !! true if the material gives the input and the model reads it
  END FUNCTION obj_IsInputUsed
END INTERFACE

!----------------------------------------------------------------------------
!                                                   PropsFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Parameters from the values of the inputs
!
! - isotropic: calls [[BulkShearFromInput]]. `isok` is false if the
!   material gives fewer than two constants, or if a modulus is not
!   positive.
! - orthotropic and transversely isotropic: `props` is `vals`, the
!   values of the inputs in order. `isok` is false if an input is not
!   given.
! - anisotropic: `vals` is the 6x6 `stiffness`, and `props` is its upper
!   triangle row by row; the lower triangle is not read. `isok` is false
!   if `stiffness` is not given.
!
! [[obj_ValidateProps]] checks that the parameters are admissible.
!
! Changes:
!   - 2026-11-26: the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/PropsFromInput_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/PropsFromInput_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PropsFromInput(obj, vals, isGiven, props, &
                                            isok, msg)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the inputs at the point, one input after another, size
    !! GetTotalInputValues
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the inputs that the material gives, size GetTotalInputs
    REAL(DFP), INTENT(INOUT) :: props(:)
    !! parameters of the point, size at least GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the inputs do not define the parameters
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_PropsFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ValidateModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the elasticity type and the axis of symmetry
!
! `isok` is false for an unknown elasticity type, and for transverse
! isotropy without `symmetryAxis`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/ValidateModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ValidateModel(obj, isok, msg)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the model is not ready
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateModel
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Update@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Stress update and tangent
!
! `stress = stress0 + C (strain - strain0)` and `D = C`, with the tangent
! of [[obj_GetElasticTangent]]. The plastic strain and the internal
! variables are not changed. `info` is always elastic.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Update_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/Update_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: strain0(6)
    !! committed total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: strain(6)
    !! current total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: stress0(6)
    !! committed stress
    REAL(DFP), INTENT(IN) :: plasticStrain0(:)
    !! committed plastic strain, size 0
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! committed internal variables, not used
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! updated stress
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! updated plastic strain, not changed
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! updated internal variables, not changed
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! tangent, the elastic tangent
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point, not used
  END SUBROUTINE obj_Update
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic parameters of the default parameters
!
! Implements the interface of [[AbstractSolidMechanicsModel_]], which has
! no `props`. The values come from the default parameters. The isotropic
! constants come from the reference moduli of
! [[obj_GetReferenceElasticParam]]. For a type other than isotropic they
! belong to the Voigt averages. `C` and `invC` are 3x3 matrices in
! plane strain and plane stress, otherwise 6x6. See [[obj_GetC]] and
! [[obj_GetInvC]].
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticParam_test_1.F90)
! - [test 3](|classes|LinearElasticModel/examples/GetElasticParam_test_3.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: shearModulus
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda
    !! Lame parameter lambda
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: stiffnessPower
    !! stiffness power, always zero
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tangent, at least 6x6
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! elastic compliance, at least 6x6
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC
    !! number of rows written to `C`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolC
    !! number of columns written to `C`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowInvC
    !! number of rows written to `invC`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolInvC
    !! number of columns written to `invC`
  END SUBROUTINE obj_GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent of the default parameters
!
! The 3D tangent comes from [[obj_GetElasticTangent]] of the default
! parameters. In plane strain the result is its 3x3 part `[11, 22, 12]`.
! In plane stress it is the 3x3 tangent with zero stresses out of the
! plane. The static condensation of `ReduceVoigtTangent_` of easifem base
! gives it. Otherwise it is the 6x6 tangent. The same steps serve every
! elasticity type.
!
! @note
! Do not set plane strain and plane stress together.
! @endnote
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!   - 2026-11-26: the other elasticity types. One procedure serves all
!     types, without the isotropic closed forms.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetC_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetC_test_2.F90)
! - [test 3](|classes|LinearElasticModel/examples/GetC_test_3.F90)
! - [test 5](|classes|LinearElasticModel/examples/GetC_test_5.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elastic tangent, at least 6x6 (3x3 in 2D)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `C`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `C`
  END SUBROUTINE obj_GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetInvC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic compliance of the default parameters
!
! Returns the inverse of the tangent of [[obj_GetC]], with the same sizes.
! In plane stress it is the 3x3 part `[11, 22, 12]` of the 3D compliance
! of [[obj_GetElasticCompliance]]. In plane strain it is the inverse of
! the plane strain tangent, by `Inv` of easifem base.
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!   - 2026-11-26: the other elasticity types. One procedure serves all
!     types, without the isotropic closed forms.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInvC_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetInvC_test_2.F90)
! - [test 3](|classes|LinearElasticModel/examples/GetInvC_test_3.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! elastic compliance, at least 6x6 (3x3 in 2D)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `invC`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `invC`
  END SUBROUTINE obj_GetInvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElasticityType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elasticity type
!
! Returns the code of `TypeElasticityOpt` of the model, isotropic by
! default.
!
! Changes:
!   - 2026-11-26: the type of the model instead of always isotropic.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticityType_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetElasticityType_test_2.F90)
! - [test 3](|classes|LinearElasticModel/examples/GetElasticityType_test_3.F90)

INTERFACE
  MODULE FUNCTION obj_GetElasticityType(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! elasticity type
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetReferenceElasticParam@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Reference bulk and shear modulus of the parameters
!
! For isotropic elasticity, they are `props(1)` and `props(2)`. For the
! other types, they are the Voigt averages of the tangent `C` of
! [[obj_GetElasticTangent]],
!
! $$ K_V = \frac{C_{11} + C_{22} + C_{33} + 2 (C_{12} + C_{23} +
! C_{13})}{9} $$
!
! $$ G_V = \frac{C_{11} + C_{22} + C_{33} - (C_{12} + C_{23} + C_{13}) +
! 3 (C_{44} + C_{55} + C_{66})}{15} $$
!
! which are the bulk and shear modulus of an isotropic `C`.
!
! Changes:
!   - 2026-11-26: the Voigt averages of the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetReferenceElasticParam_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetReferenceElasticParam_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, &
                                                      bulkModulus, &
                                                      shearModulus)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! shear modulus
  END SUBROUTINE obj_GetReferenceElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetElasticTangent@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent of the parameters
!
! - isotropic: $C = K \, I \otimes I + 2 G \, P_{dev}$ with
!   `K = props(1)` and `G = props(2)`;
! - orthotropic: the inverse of the compliance of the nine constants in
!   closed form. Its denominator is
!
! $$ \Delta = 1 - \nu_{xy} \nu_{yx} - \nu_{yz} \nu_{zy} -
! \nu_{zx} \nu_{xz} - 2 \nu_{yx} \nu_{zy} \nu_{xz} $$
!
! - transversely isotropic: the orthotropic tangent of the constants of
!   `symmetryAxis`;
! - anisotropic: the symmetric `C` of the upper triangle `props`.
!
! An unknown type gives zero.
!
! Changes:
!   - 2026-11-26: the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticTangent_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetElasticTangent_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetElasticCompliance@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the parameters
!
! - isotropic: the inverse of the isotropic tangent in closed form,
!   $\varepsilon = \mathrm{tr}(\sigma) / (9K) \, I + \mathrm{dev}(\sigma) / (2G)$;
! - orthotropic and transversely isotropic: the compliance of the
!   engineering constants, `1 / E_i` and `-nu_ij / E_i` in the normal
!   part and `1 / G_ij` in the shear part;
! - anisotropic: the inverse of `C` by its Cholesky factor, zero if `C`
!   is not positive definite.
!
! An unknown type gives zero.
!
! Changes:
!   - 2026-11-26: the other elasticity types.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticCompliance_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetElasticCompliance_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticCompliance(obj, props, invCe)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: invCe(6, 6)
    !! elastic compliance (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticCompliance
END INTERFACE

!----------------------------------------------------------------------------
!                                                ValidateProps@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Check the parameters of a point
!
! - isotropic: the check of the contract, a positive bulk and shear
!   modulus;
! - orthotropic and transversely isotropic: positive Young's and shear
!   moduli, `1 - nu_ij nu_ji > 0` for each pair of axes, and a positive
!   `Delta` of [[obj_GetElasticTangent]]. Then the compliance is
!   positive definite.
! - anisotropic: the Cholesky factor of `C` exists, so `C` is positive
!   definite.
!
! `isok` is false for an unknown type.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/ValidateProps_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/ValidateProps_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidateProps(obj, props, isok, msg)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if a parameter is not admissible
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateProps
END INTERFACE

!----------------------------------------------------------------------------
!                                               BulkShearFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Bulk and shear modulus from two elastic constants
!
! Entry `i` of `vals` and `isGiven` belongs to the isotropic input
! `GetInputName(i)` of [[LinearElasticModel_]]: `youngsModulus` (1),
! `poissonRatio` (2), `bulkModulus` (3), `shearModulus` (4) and `lambda`
! (5). The first two given constants count, in this order. It does not
! read the others. The pair E and nu gives
!
! $$ K = \frac{E}{3 (1 - 2 \nu)}, \quad G = \frac{E}{2 (1 + \nu)} $$
!
! `isok` is false if `isGiven` marks fewer than two of the five
! constants, or if a modulus is not positive.
!
! Changes:
!   - 2026-11-24: accepts more than two given constants; the first two
!     count. The constants come as the arrays `vals` and `isGiven`.
!   - 2026-11-25: moved from `AbstractSmallStrainModel_Class`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/BulkShearFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE BulkShearFromInput(vals, isGiven, bulkModulus, &
                                            shearModulus, isok)
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the constants, size at least 5
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the constants that the user gives, size at least 5
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! shear modulus
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! true if the first two given constants give positive moduli
  END SUBROUTINE BulkShearFromInput
END INTERFACE

END MODULE LinearElasticModel_Class
