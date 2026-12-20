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

MODULE VanGenuchtenMualemModel_Class
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: FEVariable_
USE GlobalData, ONLY: DFP, I4B, LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE ExceptionHandler_Class, ONLY: e
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
IMPLICIT NONE

PRIVATE
PUBLIC :: VanGenuchtenMualemModel_
PUBLIC :: VanGenuchtenMualemModelPointer_

!----------------------------------------------------------------------------
!                                                            CapillaryModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Van Genuchten-Mualem capillary model
!
! This type computes the degree of saturation `sw` and the relative
! permeability `krw` of water from the suction.
! The van Genuchten model gives `sw`.
! The Mualem model gives `krw`.
!
! The model has five parameters, stored in `params` in this order.
!
! 1. `ng`, the van Genuchten shape exponent, with `ng` > 1.
! 2. `pg`, the van Genuchten pressure scale, with `pg` > 0.
! 3. `smin`, the residual degree of saturation.
! 4. `smax`, the maximum degree of saturation.
! 5. `k`, the Mualem pore-connectivity exponent.
!
! The model computes `mg` from `ng` as `mg = 1 - 1/ng`.
! The type adds no components to [[AbstractCapillaryModel_]].
!
! Formula, for a suction `s > 0`:
!   $$ s_e = \left[1 + (s/p_g)^{n_g}\right]^{-m_g} $$
!   $$ s_w = (s_{max} - s_{min}) s_e + s_{min} $$
!   $$ k_{rw} = s_e^{k} \left[1 - (1 - s_e^{1/m_g})^{m_g}\right]^2 $$
!
! A suction `s <= 0` is a fluid pressure `>= 0`: the soil is saturated,
! so `s_e = 1`, `sw = smax` and `krw = 1`.
!
! Changes:
!
!   - 2026-12-20: A negative suction gives `sw = smax` and `krw = 1`.
!     Before, it gave NaN for a non-integer `ng` (#1259).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_1.F90)
! - [test 2](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   reads the parameters from toml
! - [test 3](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_2.F90)
!   negative suction and positive pressure
!
! See also: [[AbstractCapillaryModel_]], [[GardnerModel_]]

TYPE, EXTENDS(AbstractCapillaryModel_) :: VanGenuchtenMualemModel_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: SetParamNames => obj_SetParamNames
  !! Sets the names of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetValue1 => obj_GetValue1
  !! Gets `sw` and `krw` for one suction value
  PROCEDURE, PUBLIC, PASS(obj) :: GetValue2 => obj_GetValue2
  !! Gets `sw` and `krw` for a vector of suction values
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Reads the model from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Reads the model from a toml file; not implemented yet
END TYPE VanGenuchtenMualemModel_

!----------------------------------------------------------------------------
!                                          VanGenuchtenMualemModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a Van Genuchten-Mualem model
!
! This type wraps a pointer to [[VanGenuchtenMualemModel_]].
! Use it to build arrays of model pointers.

TYPE :: VanGenuchtenMualemModelPointer_
  CLASS(VanGenuchtenMualemModel_), POINTER :: ptr => NULL()
  !! pointer to the model; null by default
END TYPE VanGenuchtenMualemModelPointer_

!----------------------------------------------------------------------------
!                                                            GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get sw and krw from the parameters and one suction value
!
! This routine computes the degree of saturation `sw` and the relative
! permeability `krw` of water for one suction value.
! It uses the parameters in `params` and ignores those stored in `obj`;
! `GetValue` without `params` uses them, see
! [[AbstractCapillaryModel_:GetValue5]].
! In a debug build, fewer than 5 values in `params` raise an error.
!
! If `isSuction` is false, `suction` holds the fluid pressure.
! The routine then uses `-suction` as the suction.
! A suction `<= 0` (a fluid pressure `>= 0`) gives `sw = smax` and
! `krw = 1`.
!
! Changes:
!
!   - 2026-12-20: A negative suction gives `sw = smax` and `krw = 1`.
!     Before, it gave NaN for a non-integer `ng` (#1259).
!   - 2026-12-20: Debug check of the size of `params` (#1263).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_1.F90)
! - [test 2](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_2.F90)
!   negative suction and positive pressure
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   stored parameters and too few parameters
!
! See also: [[VanGenuchtenMualemModel_:GetValue2]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue1(obj, params, suction, isSuction, sw, krw)
    CLASS(VanGenuchtenMualemModel_), INTENT(INOUT) :: obj
    !! capillary model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters `ng`, `pg`, `smin`, `smax`, `k`, in this order;
    !! the size is at least 5
    REAL(DFP), INTENT(IN) :: suction
    !! suction, or fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` is the suction;
    !! if false, `suction` is the fluid pressure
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
! summary: Get vectors of sw and krw from the parameters and suctions
!
! This routine computes the degree of saturation `sw` and the relative
! permeability `krw` of water for each entry of `suction`.
! It uses the parameters in `params` and ignores those stored in `obj`;
! `GetValue` without `params` uses them, see
! [[AbstractCapillaryModel_:GetValue6]].
! In a debug build, fewer than 5 values in `params` raise an error.
!
! If `isSuction` is false, `suction` holds fluid pressures.
! The routine then uses `-suction` as the suction.
! A suction `<= 0` (a fluid pressure `>= 0`) gives `sw = smax` and
! `krw = 1`.
!
! Changes:
!
!   - 2026-12-20: A negative suction gives `sw = smax` and `krw = 1`.
!     Before, it gave NaN for a non-integer `ng` (#1259).
!   - 2026-12-20: Debug check of the size of `params` (#1263).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_1.F90)
! - [test 2](|classes|CapillaryModel/examples/VanGenuchtenMualemGetValue_test_2.F90)
!   negative suction and positive pressure
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   stored parameters and too few parameters
!
! See also: [[VanGenuchtenMualemModel_:GetValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue2(obj, params, suction, isSuction, sw, &
                                  krw)
    CLASS(VanGenuchtenMualemModel_), INTENT(INOUT) :: obj
    !! capillary model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters `ng`, `pg`, `smin`, `smax`, `k`, in this order;
    !! the size is at least 5
    REAL(DFP), INTENT(IN) :: suction(:)
    !! suctions, or fluid pressures when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions;
    !! if false, `suction` holds fluid pressures
    REAL(DFP), INTENT(INOUT) :: sw(:)
    !! degree of saturation of water, `SIZE(sw) >= SIZE(suction)`
    REAL(DFP), INTENT(INOUT) :: krw(:)
    !! relative permeability of water, `SIZE(krw) >= SIZE(suction)`
  END SUBROUTINE obj_GetValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetParamNames@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Sets the names of the parameters
!
! Sets `paramNames(1:5)` to `ng`, `pg`, `smin`, `smax` and `k`, the
! order of `params` in the van Genuchten-Mualem model. `Initiate` and
! `ImportFromToml` call it.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParamNames(obj)
    CLASS(VanGenuchtenMualemModel_), INTENT(INOUT) :: obj
    !! van Genuchten-Mualem model
  END SUBROUTINE obj_SetParamNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Import the model from a toml table
!
! This routine reads the model parameters from a toml table.
!
! 1. It deallocates `obj`.
! 2. It sets the name to `"VanGenuchtenMualem"` and the number of
!    parameters to 5, and calls `SetParamNames`.
! 3. It reads the keys `ng`, `pg`, `smin`, `smax` and `k` from `table`.
!
! A key that is missing gets the value 0.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   reads the table `[vgm]` of the toml file
!
! See also: [[VanGenuchtenMualemModel_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(VanGenuchtenMualemModel_), INTENT(INOUT) :: obj
    !! capillary model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys `ng`, `pg`, `smin`, `smax`, `k`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Import the model from a toml file
!
! This routine will read the model from a toml file.
!
! @warning
! This routine is not implemented yet.
! It does nothing, and raises an error in debug builds.
! Use `ImportFromToml1` with a toml table instead.
! @endwarning
!
! See also: [[VanGenuchtenMualemModel_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(VanGenuchtenMualemModel_), INTENT(INOUT) :: obj
    !! capillary model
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

END MODULE VanGenuchtenMualemModel_Class

