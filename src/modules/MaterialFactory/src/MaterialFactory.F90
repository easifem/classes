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
! date: 2021-08-25
! summary: Factories of material models and materials
!
!# Introduction
!
! The factories create a material model or a material from its name. The
! name is not case sensitive. Each factory returns a null pointer for an
! unknown name; in debug builds it also raises a `[CONFIG ERROR]`, and a
! release build does not check the name. The caller owns the result: it
! hands it to a material (for example
! `SolidMaterial_%SetStressStrainModel`), or deallocates it.
!
! - [[InfinitesimalStrainModelFactory]] creates every model of
!   `AbstractInfinitesimalStrainModel_`: linear elastic, von Mises,
!   Drucker-Prager, Mohr-Coulomb, Cam clay and linear poroelastic.
! - [[SolidMechanicsModelFactory]] creates the same models as solid
!   mechanics models, for `SolidMaterial_`.
! - The other factories create fluid and poromechanics models, and solid,
!   fluid and porous materials.
!
! Changes:
!   - 2026-12-02: `InfinitesimalStrainModelFactory`, and all infinitesimal
!     strain models in `SolidMechanicsModelFactory` (classes#664). An
!     unknown name returns a null pointer instead of a default object.
!   - 2026-12-18: The unknown-name error is raised in debug builds only
!     (classes#1272).
!   - 2026-12-18: Each factory raises `[START]` and `[END]` in debug
!     builds (classes#1273).
!   - 2026-12-21: `GetSolidMechanicsModelName` gives the name back
!     (classes#1293).

MODULE MaterialFactory
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterial_

IMPLICIT NONE
PRIVATE

PUBLIC :: InfinitesimalStrainModelFactory
PUBLIC :: SolidMechanicsModelFactory
PUBLIC :: GetSolidMechanicsModelName
PUBLIC :: FluidMechanicsModelFactory
PUBLIC :: PoroMechanicsModelFactory
PUBLIC :: SolidMaterialFactory
PUBLIC :: FluidMaterialFactory
PUBLIC :: PorousMaterialFactory

!----------------------------------------------------------------------------
!                                            InfinitesimalStrainModelFactory
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create an infinitesimal strain model from its name
!
! The names, in any case:
!
! - `linearElastic`, `linearElasticModel`: `LinearElasticModel_`;
! - `vonMises`, `vonMisesModel`, `J2`: `AdditiveVonMisesModel_`;
! - `druckerPrager`, `druckerPragerModel`: `AdditiveDruckerPragerModel_`;
! - `mohrCoulomb`, `mohrCoulombModel`, `MC`: `AdditiveMohrCoulombModel_`;
! - `modifiedCamClay`, `MCC`, `originalCamClay`, `OCC`, `camClay`:
!   `AdditiveCamClayModel_`;
! - `linearPoroElastic`, `linearPoroElasticModel`:
!   `LinearPoroElasticModel_`.
!
! The model is not initiated: its `ImportFromToml` or `SetParam` reads the
! options and the parameters. The Cam clay variant comes from the key `name`
! of the table of the model. An unknown name gives a null pointer; in debug
! builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/InfinitesimalStrainModelFactory_test_1.F90)
! - [test 2](|classes|MaterialFactory/examples/InfinitesimalStrainModelFactory_test_2.F90)
!   `[START]` and `[END]` of every factory
!
! See also: [[SolidMechanicsModelFactory]]

INTERFACE
  MODULE FUNCTION InfinitesimalStrainModelFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model
    CLASS(AbstractInfinitesimalStrainModel_), POINTER :: ans
    !! new model; null for an unknown name; the caller owns it
  END FUNCTION InfinitesimalStrainModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SolidMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a solid mechanics model from its name
!
! It knows the names of [[InfinitesimalStrainModelFactory]] and returns the
! model as an `AbstractSolidMechanicsModel_`. An unknown name gives a null
! pointer; in debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/SolidMechanicsModelFactory_test_1.F90)
! - [test 2](|classes|MaterialFactory/examples/SolidMechanicsModelFactory_test_2.F90)

INTERFACE
  MODULE FUNCTION SolidMechanicsModelFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! new model; null for an unknown name; the caller owns it
  END FUNCTION SolidMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                 FluidMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a fluid mechanics model from its name
!
! Names: `newtonianFluidModel`, `newtonianFluid`. An unknown name gives a null
! pointer; in debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/FluidMechanicsModelFactory_test_1.F90)
! - [test 2](|classes|MaterialFactory/examples/FluidMechanicsModelFactory_test_2.F90)

INTERFACE
  MODULE FUNCTION FluidMechanicsModelFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model
    CLASS(AbstractFluidMechanicsModel_), POINTER :: ans
    !! new model; null for an unknown name; the caller owns it
  END FUNCTION FluidMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                  PoroMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a poromechanics model from its name
!
! Names: `linearPoroElasticModel`, `linearPoroElastic`. An unknown name gives
! a null pointer; in debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/PoroMechanicsModelFactory_test_1.F90)
! - [test 2](|classes|MaterialFactory/examples/PoroMechanicsModelFactory_test_2.F90)

INTERFACE
  MODULE FUNCTION PoroMechanicsModelFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! new model; null for an unknown name; the caller owns it
  END FUNCTION PoroMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SolidMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a solid material from its name
!
! Names: `solid`, `solidMaterial`. An unknown name gives a null pointer; in
! debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/SolidMaterialFactory_test_1.F90)
! - [test 2](|classes|MaterialFactory/examples/SolidMaterialFactory_test_2.F90)

INTERFACE
  MODULE FUNCTION SolidMaterialFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material type
    CLASS(SolidMaterial_), POINTER :: ans
    !! new material; null for an unknown name; the caller owns it
  END FUNCTION SolidMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FluidMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a fluid material from its name
!
! Names: `fluidMaterial`, `fluid`. An unknown name gives a null pointer; in
! debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/FluidMaterialFactory_test_1.F90)
! - [test 1](|classes|MaterialFactory/examples/SolidMaterialFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION FluidMaterialFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material type
    CLASS(FluidMaterial_), POINTER :: ans
    !! new material; null for an unknown name; the caller owns it
  END FUNCTION FluidMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      PorousMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Create a porous material from its name
!
! Names: `porousMaterial`, `porous`. An unknown name gives a null pointer; in
! debug builds it also raises a `[CONFIG ERROR]`.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/PorousMaterialFactory_test_1.F90)
! - [test 1](|classes|MaterialFactory/examples/SolidMaterialFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION PorousMaterialFactory(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material type
    CLASS(PorousMaterial_), POINTER :: ans
    !! new material; null for an unknown name; the caller owns it
  END FUNCTION PorousMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetSolidMechanicsModelName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Name of a solid mechanics model, as its factory knows it
!
! Returns the name that [[SolidMechanicsModelFactory]] needs to create a
! model of the same type as `obj`. The materials write it to an HDF5 file,
! so that `Import` can create the model again. A type that the factory does
! not know gives an empty name and an error in debug builds.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the model
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/GetSolidMechanicsModelName_test_1.F90)
!
! See also: [[SolidMechanicsModelFactory]]

INTERFACE
  MODULE FUNCTION GetSolidMechanicsModelName(obj) RESULT(ans)
    CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
    !! solid mechanics model
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the model
  END FUNCTION GetSolidMechanicsModelName
END INTERFACE

END MODULE MaterialFactory
