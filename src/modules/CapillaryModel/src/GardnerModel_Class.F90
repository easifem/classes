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
!

MODULE GardnerModel_Class
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: FEVariable_
USE GlobalData, ONLY: DFP, I4B, LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE ExceptionHandler_Class, ONLY: e
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
IMPLICIT NONE

PRIVATE
PUBLIC :: GardnerModel_
PUBLIC :: GardnerModelPointer_

!----------------------------------------------------------------------------
!                                                            CapillaryModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Gardner capillary model
!
! `GardnerModel_` is the Gardner model of the soil water retention curve.
! It gives the degree of saturation `sw` and the relative permeability
! `krw` of water from the suction.
!
! The model has four parameters, stored in this order in `params`:
! `pe`, `pg`, `smin` and `smax`.
!
! `GardnerModel_` adds no components to `AbstractCapillaryModel_`.
! It overrides `GetValue1`, `GetValue2` and `ImportFromToml1`.
!
! Formula:
!   $$ s_e = \min\left(1, \exp\frac{p_e - s}{p_g}\right) $$
!   $$ s_w = (s_{max} - s_{min}) s_e + s_{min}, \quad k_{rw} = s_e $$
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GardnerGetValue_test_1.F90)
!   computes `sw` and `krw`
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   reads the parameters from toml

TYPE, EXTENDS(AbstractCapillaryModel_) :: GardnerModel_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: SetParamNames => obj_SetParamNames
  !! Sets the names of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetValue1 => obj_GetValue1
  !! Gets `sw` and `krw` for one suction
  PROCEDURE, PUBLIC, PASS(obj) :: GetValue2 => obj_GetValue2
  !! Gets `sw` and `krw` for a vector of suctions
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Reads the model from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Reads the model from a toml file (not finished)
END TYPE GardnerModel_

!----------------------------------------------------------------------------
!                                                     CapillaryModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `GardnerModel_`
!
! Wraps a pointer, so that one can build arrays of Gardner models.

TYPE :: GardnerModelPointer_
  CLASS(GardnerModel_), POINTER :: ptr => NULL()
  !! pointer to a Gardner model, null by default
END TYPE GardnerModelPointer_

!----------------------------------------------------------------------------
!                                                            GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get sw and krw from input parameters and suction
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for one value of suction.
!
! The routine reads `pe`, `pg`, `smin` and `smax` from `params(1:4)`.
! It does not use the parameters stored in `obj`; `GetValue` without
! `params` does, see [[AbstractCapillaryModel_:GetValue5]].
! In a debug build, fewer than 4 values in `params` raise an error.
!
! Changes:
!
!   - 2026-12-20: Debug check of the size of `params` (#1263).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GardnerGetValue_test_1.F90)
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   with parameters read from toml
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   stored parameters and too few parameters
!
! See also: [[GardnerModel_Class:obj_GetValue2]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue1(obj, params, suction, isSuction, sw, krw)
    CLASS(GardnerModel_), INTENT(INOUT) :: obj
    !! Gardner model
    REAL(DFP), INTENT(IN) :: params(:)
    !! parameters `pe`, `pg`, `smin` and `smax`, at least 4 values
    REAL(DFP), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` is the suction. Otherwise `suction` is the
    !! fluid pressure and the suction is `-suction`.
    REAL(DFP), INTENT(OUT) :: sw
    !! degree of saturation of water
    REAL(DFP), INTENT(OUT) :: krw
    !! relative permeability of water
  END SUBROUTINE obj_GetValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get a vector of sw and krw from parameters and suctions
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for a vector of suctions.
!
! The routine reads `pe`, `pg`, `smin` and `smax` from `params(1:4)`.
! It does not use the parameters stored in `obj`; `GetValue` without
! `params` does, see [[AbstractCapillaryModel_:GetValue6]].
! In a debug build, fewer than 4 values in `params` raise an error.
!
! @note
! `sw` and `krw` must have at least `SIZE(suction)` entries. The routine
! does not allocate them.
! @endnote
!
! Changes:
!
!   - 2026-12-20: Debug check of the size of `params` (#1263).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GardnerGetValue_test_1.F90)
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   stored parameters and too few parameters
!
! See also: [[GardnerModel_Class:obj_GetValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue2(obj, params, suction, isSuction, sw, &
                                  krw)
    CLASS(GardnerModel_), INTENT(INOUT) :: obj
    !! Gardner model
    REAL(DFP), INTENT(IN) :: params(:)
    !! parameters `pe`, `pg`, `smin` and `smax`, at least 4 values
    REAL(DFP), INTENT(IN) :: suction(:)
    !! suctions, or fluid pressures when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    REAL(DFP), INTENT(INOUT) :: sw(:)
    !! degree of saturation of water, one value per suction
    REAL(DFP), INTENT(INOUT) :: krw(:)
    !! relative permeability of water, one value per suction
  END SUBROUTINE obj_GetValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetParamNames@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Sets the names of the parameters
!
! Sets `paramNames(1:4)` to `pe`, `pg`, `smin` and `smax`, the order of
! `params` in the Gardner model. `Initiate` and `ImportFromToml` call
! it.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParamNames(obj)
    CLASS(GardnerModel_), INTENT(INOUT) :: obj
    !! Gardner model
  END SUBROUTINE obj_SetParamNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Import from toml
!
! Reads the four parameters of the Gardner model from a toml table.
!
! 1. It deallocates `obj`.
! 2. It sets `obj%name` to `"Gardner"` and `obj%totalParameters` to 4,
!    and calls `SetParamNames`.
! 3. It reads the keys `pe`, `pg`, `smin` and `smax` into `obj%params`.
!
! A key that is missing gets the value 0. In a debug build, a missing
! key raises an error.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!
! See also: [[GardnerModel_Class:obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GardnerModel_), INTENT(INOUT) :: obj
    !! Gardner model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table with the keys `pe`, `pg`, `smin` and `smax`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Import the Gardner model from a toml file
!
! Reads the Gardner model from the table `tomlName` of a toml file.
!
! @note
! This routine is not finished. It sets nothing and raises an error in
! a debug build. Use `ImportFromToml` with a toml table instead.
! @endnote
!
! See also: [[GardnerModel_Class:obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GardnerModel_), INTENT(INOUT) :: obj
    !! Gardner model
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the model
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file that is already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the toml table; not used yet
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

END MODULE GardnerModel_Class

