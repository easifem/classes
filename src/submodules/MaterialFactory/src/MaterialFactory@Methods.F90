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
! summary: Implementation of the factories of models and materials

SUBMODULE(MaterialFactory) Methods
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MaterialFactory"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                            InfinitesimalStrainModelFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE InfinitesimalStrainModelFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "InfinitesimalStrainModelFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("LINEARELASTIC", "LINEARELASTICMODEL")
  ALLOCATE (LinearElasticModel_ :: ans)
CASE ("VONMISES", "VONMISESMODEL", "J2")
  ALLOCATE (AdditiveVonMisesModel_ :: ans)
CASE ("DRUCKERPRAGER", "DRUCKERPRAGERMODEL")
  ALLOCATE (AdditiveDruckerPragerModel_ :: ans)
CASE ("MOHRCOULOMB", "MOHRCOULOMBMODEL", "MC")
  ALLOCATE (AdditiveMohrCoulombModel_ :: ans)
CASE ("MODIFIEDCAMCLAY", "MCC", "ORIGINALCAMCLAY", "OCC", "CAMCLAY")
  ALLOCATE (AdditiveCamClayModel_ :: ans)
CASE ("LINEARPOROELASTIC", "LINEARPOROELASTICMODEL")
  ALLOCATE (LinearPoroElasticModel_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown infinitesimal strain '// &
                    'model name = '//TRIM(name)//'. It should be '// &
                    'linearElastic, vonMises (J2), druckerPrager, '// &
                    'mohrCoulomb, modifiedCamClay, originalCamClay or '// &
                    'linearPoroElastic.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE InfinitesimalStrainModelFactory

!----------------------------------------------------------------------------
!                                                 SolidMechanicsModelFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE SolidMechanicsModelFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SolidMechanicsModelFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => InfinitesimalStrainModelFactory(name)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE SolidMechanicsModelFactory

!----------------------------------------------------------------------------
!                                                 GetSolidMechanicsModelName
!----------------------------------------------------------------------------

MODULE PROCEDURE GetSolidMechanicsModelName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetSolidMechanicsModelName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT TYPE (obj)
TYPE IS (LinearElasticModel_)
  ans = "linearElasticModel"
TYPE IS (LinearPoroElasticModel_)
  ans = "linearPoroElasticModel"
TYPE IS (AdditiveVonMisesModel_)
  ans = "vonMises"
TYPE IS (AdditiveDruckerPragerModel_)
  ans = "druckerPrager"
TYPE IS (AdditiveMohrCoulombModel_)
  ans = "mohrCoulomb"
TYPE IS (AdditiveCamClayModel_)
  ans = "modifiedCamClay"
CLASS DEFAULT
  ans = ""
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: No case found for this type')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE GetSolidMechanicsModelName

!----------------------------------------------------------------------------
!                                                 FluidMechanicsModelFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE FluidMechanicsModelFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "FluidMechanicsModelFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("NEWTONIANFLUIDMODEL", "NEWTONIANFLUID")
  ALLOCATE (NewtonianFluidModel_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown fluid mechanics model '// &
                    'name = '//TRIM(name)//'. It should be '// &
                    'newtonianFluidModel.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE FluidMechanicsModelFactory

!----------------------------------------------------------------------------
!                                                  PoroMechanicsModelFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE PoroMechanicsModelFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "PoroMechanicsModelFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("LINEARPOROELASTICMODEL", "LINEARPOROELASTIC")
  ALLOCATE (LinearPoroElasticModel_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown poromechanics model '// &
                    'name = '//TRIM(name)//'. It should be '// &
                    'linearPoroElasticModel.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE PoroMechanicsModelFactory

!----------------------------------------------------------------------------
!                                                       SolidMaterialFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE SolidMaterialFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SolidMaterialFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("SOLID", "SOLIDMATERIAL")
  ALLOCATE (SolidMaterial_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown material type = '// &
                    TRIM(name)//'. It should be solidMaterial.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE SolidMaterialFactory

!----------------------------------------------------------------------------
!                                                       FluidMaterialFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE FluidMaterialFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "FluidMaterialFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("FLUIDMATERIAL", "FLUID")
  ALLOCATE (FluidMaterial_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown material type = '// &
                    TRIM(name)//'. It should be fluidMaterial.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE FluidMaterialFactory

!----------------------------------------------------------------------------
!                                                      PorousMaterialFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE PorousMaterialFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "PorousMaterialFactory()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()

SELECT CASE (UpperCase(TRIM(name)))
CASE ("POROUSMATERIAL", "POROUS")
  ALLOCATE (PorousMaterial_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown material type = '// &
                    TRIM(name)//'. It should be porousMaterial.')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE PorousMaterialFactory

END SUBMODULE Methods
