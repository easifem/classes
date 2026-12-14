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
! date:         25 Aug 2021
! summary: This module is a factory modules for the material module

MODULE MaterialFactory
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE ExceptionHandler_Class, ONLY: e

IMPLICIT NONE

PRIVATE

CHARACTER(*), PARAMETER :: modName = "MaterialFactory"

PUBLIC :: SolidMechanicsModelFactory
PUBLIC :: FluidMechanicsModelFactory
PUBLIC :: PoroMechanicsModelFactory
PUBLIC :: SolidMaterialFactory
PUBLIC :: FluidMaterialFactory
PUBLIC :: PorousMaterialFactory

!----------------------------------------------------------------------------
!                                               SolidMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new solid mechanics model chosen by name
!
! Allocates a solid mechanics model and returns a pointer to it.
! The name is not case sensitive.
! The only name available now is `"LinearElasticModel"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `LinearElasticModel_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/SolidMechanicsModelFactory_test_1.F90)
!
! See also: [[PoroMechanicsModelFactory]], [[SolidMaterialFactory]]

INTERFACE
  MODULE FUNCTION SolidMechanicsModelFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model, for example `"LinearElasticModel"`
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! newly allocated model
  END FUNCTION SolidMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                               FluidMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new fluid mechanics model chosen by name
!
! Allocates a fluid mechanics model and returns a pointer to it.
! The name is not case sensitive.
! The names available now are `"NewtonianFluidModel"` and
! `"NewtonianFluid"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `NewtonianFluidModel_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/FluidMechanicsModelFactory_test_1.F90)
!
! See also: [[FluidMaterialFactory]]

INTERFACE
  MODULE FUNCTION FluidMechanicsModelFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model, for example `"NewtonianFluidModel"`
    CLASS(AbstractFluidMechanicsModel_), POINTER :: ans
    !! newly allocated model
  END FUNCTION FluidMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                               PoroMechanicsModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new poro-mechanics model chosen by name
!
! Allocates a poro-mechanics model and returns a pointer to it.
! The name is not case sensitive.
! The only name available now is `"LinearPoroElasticModel"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `LinearPoroElasticModel_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/PoroMechanicsModelFactory_test_1.F90)
!
! See also: [[SolidMechanicsModelFactory]], [[PorousMaterialFactory]]

INTERFACE
  MODULE FUNCTION PoroMechanicsModelFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the model, for example `"LinearPoroElasticModel"`
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! newly allocated model
  END FUNCTION PoroMechanicsModelFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SolidMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new solid material chosen by name
!
! Allocates a solid material and returns a pointer to it.
! The name is not case sensitive.
! The names available now are `"Solid"` and `"SolidMaterial"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `SolidMaterial_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/SolidMaterialFactory_test_1.F90)
!
! See also: [[SolidMechanicsModelFactory]]

INTERFACE
  MODULE FUNCTION SolidMaterialFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material, for example `"SolidMaterial"`
    CLASS(SolidMaterial_), POINTER :: ans
    !! newly allocated material
  END FUNCTION SolidMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      FluidMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new fluid material chosen by name
!
! Allocates a fluid material and returns a pointer to it.
! The name is not case sensitive.
! The only name available now is `"FluidMaterial"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `FluidMaterial_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/FluidMaterialFactory_test_1.F90)
!
! See also: [[FluidMechanicsModelFactory]]

INTERFACE
  MODULE FUNCTION FluidMaterialFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material, for example `"FluidMaterial"`
    CLASS(FluidMaterial_), POINTER :: ans
    !! newly allocated material
  END FUNCTION FluidMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      PorousMaterialFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a new porous material chosen by name
!
! Allocates a porous material and returns a pointer to it.
! The name is not case sensitive.
! The only name available now is `"PorousMaterial"`.
!
! @note
! An unknown name raises an error.
! By default this error stops the program. If stop on error is off,
! the function returns a `PorousMaterial_`.
! @endnote
!
! The caller owns the returned pointer.
!
! Examples
!
! - [test 1](|classes|MaterialFactory/examples/PorousMaterialFactory_test_1.F90)
!
! See also: [[PoroMechanicsModelFactory]]

INTERFACE
  MODULE FUNCTION PorousMaterialFactory(name) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material, for example `"PorousMaterial"`
    CLASS(PorousMaterial_), POINTER :: ans
    !! newly allocated material
  END FUNCTION PorousMaterialFactory
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MaterialFactory
