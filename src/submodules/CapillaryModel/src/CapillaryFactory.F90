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

MODULE CapillaryFactory
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE StringUtility, ONLY: UpperCase
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE
PRIVATE
PUBLIC :: CapillaryModelFactory
PUBLIC :: GetCapillaryModelName

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "CapillaryFactory"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                      CapillaryModelFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Create a capillary model from its name
!
! This function allocates a capillary model and returns a pointer to it.
! The name is not case sensitive.
!
! The supported names are:
!
! - `"VanGenuchtenMualem"`, which gives a `VanGenuchtenMualemModel_`,
! - `"Gardner"`, which gives a `GardnerModel_`.
!
! @warning
! The names `"VanGenuchtenBurdine"` and `"BrooksCorey"` are not
! implemented yet.
! An unknown name does not allocate a model, so the result stays
! unassociated.
! In debug builds, these cases raise an error.
! @endwarning
!
! The caller owns the allocated model.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/CapillaryModelFactory_test_1.F90)
!
! See also: [[VanGenuchtenMualemModel_]], [[GardnerModel_]]

FUNCTION CapillaryModelFactory(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the model
  CLASS(AbstractCapillaryModel_), POINTER :: ans
  !! pointer to the new model

  CHARACTER(:), ALLOCATABLE :: astr
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "CapillaryModelFactory()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  astr = UpperCase(TRIM(name))

  SELECT CASE (astr)
  CASE ("VANGENUCHTENMUALEM")
    ALLOCATE (VanGenuchtenMualemModel_ :: ans)

  CASE ("VANGENUCHTENBURDINE")
    ! ALLOCATE (VanGenuchtenMualemModel_ :: ans)

#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'VANGENUCHTENBURDINE model is not implemented yet:')
#endif

  CASE ("GARDNER")
    ALLOCATE (GardnerModel_ :: ans)

  CASE ("BROOKSCOREY")

#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'Brooks-Corey model is not implemented yet:')
#endif

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL AssertError1(math%no, myName, &
                      "no case found for name="//astr)
#endif

  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION CapillaryModelFactory

!----------------------------------------------------------------------------
!                                                      GetCapillaryModelName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Name of a capillary model, as its factory knows it
!
! Returns the name that [[CapillaryModelFactory]] needs to create a model of
! the same type as `obj`. The materials write it to an HDF5 file, so that
! `Import` can create the model again. A type that the factory does not
! know gives an empty name and an error in debug builds.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the model
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Export_test_1.F90)
!
! See also: [[CapillaryModelFactory]]

FUNCTION GetCapillaryModelName(obj) RESULT(ans)
  CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
  !! capillary model
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the model

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetCapillaryModelName()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  SELECT TYPE (obj)
  TYPE IS (GardnerModel_)
    ans = "Gardner"
  TYPE IS (VanGenuchtenMualemModel_)
    ans = "VanGenuchtenMualem"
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
END FUNCTION GetCapillaryModelName

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END MODULE CapillaryFactory
