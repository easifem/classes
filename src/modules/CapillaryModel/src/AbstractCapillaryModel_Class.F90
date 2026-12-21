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

MODULE AbstractCapillaryModel_Class
USE BaseType, ONLY: FEVariable_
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
PUBLIC :: AbstractCapillaryModel_
PUBLIC :: AbstractCapillaryModelPointer_

INTEGER(I4B), PARAMETER :: MAX_CAPILLARY_PARAMETERS = 20_I4B
INTEGER(I4B), PARAMETER :: MAX_STRING_LEN = 256_I4B

!----------------------------------------------------------------------------
!                                                            CapillaryModel_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Abstract parent type of the capillary models
!
! `AbstractCapillaryModel_` holds the data that every capillary model
! shares. A capillary model gives the degree of saturation `sw` and the
! relative permeability `krw` of water from the suction.
!
! The components store the name of the model and its parameters. The
! first `totalParameters` entries of `params` and `paramNames` are in use.
! [[AbstractCapillaryModel_:Initiate]] or `ImportFromToml` sets them.
! A concrete model, such as `GardnerModel_`, implements the deferred
! bindings `GetValue1`, `GetValue2` and `ImportFromToml1`, which reads a
! toml table, and overrides `SetParamNames`. It inherits
! `ImportFromToml2`, which reads a table of a toml file and calls
! `ImportFromToml1`.
!
! Changes:
!
!   - 2026-12-20: `ImportFromToml2` reads the model from a toml file; the
!     concrete models inherit it (#1262).
!   - 2026-12-20: `GetValue1`, `GetValue2` and `ImportFromToml1` are
!     deferred. Before, they were unfinished routines that raised an
!     error in a debug build, and a concrete model overrode them (#1264).
!   - 2026-12-21: `Export` and `Import` to an HDF5 file (#1292).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   reads a Gardner model and a van Genuchten-Mualem model
! - [test 2](|classes|CapillaryModel/examples/ImportFromToml_test_2.F90)
!   reads them from a toml file

TYPE, ABSTRACT :: AbstractCapillaryModel_
  INTEGER(I4B) :: totalParameters = math%zero_i
  !! number of parameters in use, default 0
  REAL(DFP) :: params(MAX_CAPILLARY_PARAMETERS)
  !! values of the parameters, in the order of `paramNames`
  CHARACTER(MAX_STRING_LEN) :: name = ""
  !! name of the capillary model, default empty
  CHARACTER(MAX_STRING_LEN) :: paramNames(MAX_CAPILLARY_PARAMETERS)
  !! names of the parameters, `paramNames(ii)` names `params(ii)`
CONTAINS

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the model from its name and its parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetParamNames => obj_SetParamNames
  !! Sets the names of the parameters; a concrete model overrides it
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    DEALLOCATE => obj_Deallocate
  !! Deallocate the capillary model
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of capillary model
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalParameters => obj_GetTotalParameters
  !! Returns `totalParameters`
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetParameters => obj_GetParameters
  !! Copies the parameters into an array
  PROCEDURE(obj_GetValue1), DEFERRED, PUBLIC, PASS(obj) :: GetValue1
  !! Gets `sw` and `krw` for one suction; a concrete model implements it
  PROCEDURE(obj_GetValue2), DEFERRED, PUBLIC, PASS(obj) :: GetValue2
  !! Gets `sw` and `krw` for a vector of suctions; a concrete model
  !! implements it
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetValue3 => &
    obj_GetValue3
  !! Gets `sw` and `krw` for an `FEVariable_` suction
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetValue4 => &
    obj_GetValue4
  !! Gets `sw` and `krw` for `FEVariable_` parameters and suction
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetValue5 => &
    obj_GetValue5
  !! Gets `sw` and `krw` for one suction with the stored parameters
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetValue6 => &
    obj_GetValue6
  !! Gets `sw` and `krw` for a vector of suctions with the stored
  !! parameters
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetValue7 => &
    obj_GetValue7
  !! Gets `sw` and `krw` for an `FEVariable_` suction with the stored
  !! parameters
  GENERIC, PUBLIC :: GetValue => GetValue1, GetValue2, &
    GetValue3, GetValue4, GetValue5, GetValue6, GetValue7
  !! Generic name of the `GetValue` methods
  PROCEDURE(obj_ImportFromToml1), DEFERRED, PUBLIC, PASS(obj) :: &
    ImportFromToml1
  !! Reads the model from a toml table; a concrete model implements it
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Reads the model from a table of a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Generic name of the `ImportFromToml` methods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Writes the model to an HDF5 file
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Reads the model from an HDF5 file
END TYPE AbstractCapillaryModel_

!----------------------------------------------------------------------------
!                                                     CapillaryModelPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an `AbstractCapillaryModel_`
!
! Wraps a pointer, so that one can build arrays of capillary models.
! The pointer can point to any concrete model.

TYPE :: AbstractCapillaryModelPointer_
  CLASS(AbstractCapillaryModel_), POINTER :: ptr => NULL()
  !! pointer to a capillary model, null by default
END TYPE AbstractCapillaryModelPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Initiate capillary model
!
! Initiates the capillary model from its name and its parameters,
! without a toml table.
!
! 1. It calls `DEALLOCATE`.
! 2. It stores `modelName` in `name`, `totalParameters`, and
!    `params(1:totalParameters)`. Entries of `params` after
!    `totalParameters` are ignored.
! 3. It calls [[AbstractCapillaryModel_:SetParamNames]], so the concrete
!    model sets the names of its parameters.
!
! `params` must be in the order of the model: `pe, pg, smin, smax` for
! `GardnerModel_`, and `ng, pg, smin, smax, k` for
! `VanGenuchtenMualemModel_`.
!
! In a debug build the routine raises an error and leaves the model
! empty if `totalParameters` is negative, larger than `SIZE(params)` or
! larger than the capacity of the model (20).
!
! Changes:
!
!   - 2026-12-20: Implemented. Before, it set nothing and raised a WIP
!     error in debug builds (#1261).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Initiate_test_1.F90)
!
! See also: [[AbstractCapillaryModel_:SetParamNames]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, modelName, params, totalParameters)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    CHARACTER(*), INTENT(IN) :: modelName
    !! name of the model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters
    INTEGER(I4B), INTENT(IN) :: totalParameters
    !! total number of parameters
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetParamNames@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Sets the names of the parameters
!
! A concrete model overrides this routine and sets
! `paramNames(1:totalParameters)` to the names of its parameters.
! [[AbstractCapillaryModel_:Initiate]] and `ImportFromToml` call it.
! This default sets the names to blanks.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParamNames(obj)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
  END SUBROUTINE obj_SetParamNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Deallocate capillary model
!
! Resets the capillary model to its empty state.
!
! This clears `name` and sets `totalParameters` to zero. It also clears
! the first `totalParameters` entries of `params` and `paramNames`.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Display capillary model
!
! Prints the capillary model.
!
! The output has these lines, in this order:
!
! 1. the message `msg`,
! 2. the model name,
! 3. the total number of parameters,
! 4. each parameter, labelled with its name.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1245).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
    !! capillary model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the model
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file; the default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalParameters@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Get total parameters
!
! Returns the number of parameters of the capillary model.
!
! Returns:
!   ans : INTEGER(I4B) - value of `obj%totalParameters`
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   after reading a Gardner model

INTERFACE
  MODULE FUNCTION obj_GetTotalParameters(obj) RESULT(ans)
    CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
    !! capillary model
    INTEGER(I4B) :: ans
    !! total number of parameters
  END FUNCTION obj_GetTotalParameters
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetParameters@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Get parameters from AbstractCapillaryModel
!
! Copies the parameters of the capillary model into `ans`.
!
! The routine fills `ans(1:tsize)`. It does not allocate `ans`, so `ans`
! must hold at least `obj%totalParameters` values.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   after reading a Gardner model

INTERFACE
  MODULE SUBROUTINE obj_GetParameters(obj, ans, tsize)
    CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
    !! capillary model
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! parameters, filled in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of parameters written to `ans`
  END SUBROUTINE obj_GetParameters
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get Sw and Krw from input parameters and suction
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for one value of suction. The model parameters come
! from `params`, not from `obj`. `params` holds at least the parameters
! of the model, in its order; a concrete model checks the size in a
! debug build. To use the parameters stored in `obj`, call `GetValue`
! without `params`, see [[obj_GetValue5]].
!
! This is a deferred binding: every concrete model implements it.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   with the Gardner model
! - [test 1](|classes|CapillaryModel/examples/GardnerGetValue_test_1.F90)
!   with the Gardner model
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   too few parameters

ABSTRACT INTERFACE
  SUBROUTINE obj_GetValue1(obj, params, suction, isSuction, sw, krw)
    IMPORT :: AbstractCapillaryModel_, DFP, LGT
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters
    REAL(DFP), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` is the suction. Otherwise `suction` is the
    !! fluid pressure and the suction is `-suction`.
    REAL(DFP), INTENT(OUT) :: sw
    !! degree of saturation
    REAL(DFP), INTENT(OUT) :: krw
    !! relative permeability of water
  END SUBROUTINE obj_GetValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get a vector of Sw and Krw from parameters and suctions
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for a vector of suctions. The model parameters come
! from `params`, not from `obj`. `params` holds at least the parameters
! of the model, in its order; a concrete model checks the size in a
! debug build. To use the parameters stored in `obj`, call `GetValue`
! without `params`, see [[obj_GetValue6]].
!
! This is a deferred binding: every concrete model implements it.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GetValue_test_1.F90)
!   with the Gardner model
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   too few parameters
!
! See also: [[obj_GetValue3]]

ABSTRACT INTERFACE
  SUBROUTINE obj_GetValue2(obj, params, suction, isSuction, sw, krw)
    IMPORT :: AbstractCapillaryModel_, DFP, LGT
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters
    REAL(DFP), INTENT(IN) :: suction(:)
    !! suctions, or fluid pressures when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    REAL(DFP), INTENT(INOUT) :: sw(:)
    !! degree of saturation, same size as `suction`
    REAL(DFP), INTENT(INOUT) :: krw(:)
    !! relative permeability of water, same size as `suction`
  END SUBROUTINE obj_GetValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get FEVariable of Sw and Krw from parameters and suctions
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water from a suction given as an `FEVariable_`.
!
! 1. It copies `suction` to `sw` and `krw` with `Copy` of
!    `FEVariable_Method`. So `sw` and `krw` get `isInit`, `s`, `tshape`,
!    `defineOn`, `varType`, `rank` and `len` of `suction`. `val` is
!    reallocated only if its capacity is smaller than `suction%len`;
!    otherwise the allocation and the capacity are kept.
! 2. It calls the vector version of `GetValue` with the values of
!    `suction`. The results go into `sw%val(1:len)` and
!    `krw%val(1:len)`.
!
! `sw` and `krw` need not be initiated. To use the parameters stored in
! `obj`, call `GetValue` without `params`, see [[obj_GetValue7]].
!
! Changes:
!
!   - 2026-12-20: `sw` and `krw` get all fields of `suction`, and `val`
!     is allocated when needed. Before, `val` had to be allocated by the
!     caller, and `isInit`, `rank`, `varType` and `defineOn` were not
!     set (#1260).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GetValue_test_1.F90)
!   with the Gardner model
! - [test 2](|classes|CapillaryModel/examples/GetValue_test_2.F90)
!   `sw` and `krw` not initiated, too small or reused
!
! See also: [[obj_GetValue2]], [[obj_GetValue4]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue3(obj, params, suction, isSuction, sw, krw)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    REAL(DFP), INTENT(IN) :: params(:)
    !! model parameters
    TYPE(FEVariable_), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    TYPE(FEVariable_), INTENT(INOUT) :: sw
    !! degree of saturation, with the shape and length of `suction`
    TYPE(FEVariable_), INTENT(INOUT) :: krw
    !! relative permeability of water, with the shape and length of
    !! `suction`
  END SUBROUTINE obj_GetValue3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Get FEVariable of Sw and Krw from parameters and suctions
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water. The model parameters and the suction are both given as
! `FEVariable_`.
!
! The routine takes the values `params%val(1:params%len)` and calls the
! version of `GetValue` that has real parameters and an `FEVariable_`
! suction. `sw` and `krw` get the fields of `suction`; they need not be
! initiated, see [[obj_GetValue3]].
!
! Changes:
!
!   - 2026-12-20: `sw` and `krw` need not be initiated (#1260).
!   - 2026-12-20: Only the first `params%len` values are used. Before,
!     the whole `params%val` was passed, so a short `params` used old
!     values beyond `len` (#1263).
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/GetValue_test_1.F90)
!   with the Gardner model
! - [test 2](|classes|CapillaryModel/examples/GetValue_test_2.F90)
!   `sw` and `krw` not initiated
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   `params%val` larger than `params%len`
!
! See also: [[obj_GetValue3]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue4(obj, params, suction, isSuction, sw, krw)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    TYPE(FEVariable_), INTENT(IN) :: params
    !! model parameters; the routine reads `params%val(1:params%len)`
    TYPE(FEVariable_), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    TYPE(FEVariable_), INTENT(INOUT) :: sw
    !! degree of saturation, with the shape and length of `suction`
    TYPE(FEVariable_), INTENT(INOUT) :: krw
    !! relative permeability of water, with the shape and length of
    !! `suction`
  END SUBROUTINE obj_GetValue4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Get Sw and Krw from the stored parameters and one suction
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for one value of suction. The model parameters are the
! ones stored in `obj` by [[AbstractCapillaryModel_:Initiate]] or
! `ImportFromToml`, that is `obj%params(1:obj%totalParameters)`.
!
! The routine calls the version of `GetValue` with `params`, so it gives
! the same result as `GetValue` with the parameters of `GetParameters`.
! In a debug build, a model without parameters raises the error of the
! concrete model about too few parameters.
!
! Examples
!
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   Gardner and van Genuchten-Mualem models
!
! See also: [[obj_GetValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue5(obj, suction, isSuction, sw, krw)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model with stored parameters
    REAL(DFP), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` is the suction. Otherwise `suction` is the
    !! fluid pressure and the suction is `-suction`.
    REAL(DFP), INTENT(OUT) :: sw
    !! degree of saturation
    REAL(DFP), INTENT(OUT) :: krw
    !! relative permeability of water
  END SUBROUTINE obj_GetValue5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Get Sw and Krw from the stored parameters and suctions
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water for a vector of suctions. The model parameters are the
! ones stored in `obj`, that is `obj%params(1:obj%totalParameters)`.
!
! The routine calls the vector version of `GetValue` with `params`, so
! it gives the same result as that version with the parameters of
! `GetParameters`. In a debug build, a model without parameters raises
! the error of the concrete model about too few parameters.
!
! Examples
!
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   Gardner and van Genuchten-Mualem models
!
! See also: [[obj_GetValue2]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue6(obj, suction, isSuction, sw, krw)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model with stored parameters
    REAL(DFP), INTENT(IN) :: suction(:)
    !! suctions, or fluid pressures when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    REAL(DFP), INTENT(INOUT) :: sw(:)
    !! degree of saturation, same size as `suction`
    REAL(DFP), INTENT(INOUT) :: krw(:)
    !! relative permeability of water, same size as `suction`
  END SUBROUTINE obj_GetValue6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-20
! summary: Get FEVariable of Sw and Krw from the stored parameters
!
! Computes the degree of saturation `sw` and the relative permeability
! `krw` of water from a suction given as an `FEVariable_`. The model
! parameters are the ones stored in `obj`, that is
! `obj%params(1:obj%totalParameters)`.
!
! The routine calls the version of `GetValue` with real parameters and
! an `FEVariable_` suction, see [[obj_GetValue3]]. So `sw` and `krw` get
! the fields of `suction` and need not be initiated. In a debug build, a
! model without parameters raises the error of the concrete model about
! too few parameters.
!
! Examples
!
! - [test 3](|classes|CapillaryModel/examples/GetValue_test_3.F90)
!   Gardner and van Genuchten-Mualem models
!
! See also: [[obj_GetValue3]]

INTERFACE
  MODULE SUBROUTINE obj_GetValue7(obj, suction, isSuction, sw, krw)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model with stored parameters
    TYPE(FEVariable_), INTENT(IN) :: suction
    !! suction, or the fluid pressure when `isSuction` is false
    LOGICAL(LGT), INTENT(IN) :: isSuction
    !! if true, `suction` holds suctions. Otherwise `suction` holds
    !! fluid pressures and the suction is `-suction`.
    TYPE(FEVariable_), INTENT(INOUT) :: sw
    !! degree of saturation, with the shape and length of `suction`
    TYPE(FEVariable_), INTENT(INOUT) :: krw
    !! relative permeability of water, with the shape and length of
    !! `suction`
  END SUBROUTINE obj_GetValue7
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Import from toml
!
! Reads the capillary model from a toml table.
!
! This is a deferred binding: every concrete model, such as
! `GardnerModel_`, implements it.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/ImportFromToml_test_1.F90)
!   with the Gardner model
!
! See also: [[obj_ImportFromToml2]]

ABSTRACT INTERFACE
  SUBROUTINE obj_ImportFromToml1(obj, table)
    IMPORT :: AbstractCapillaryModel_, toml_table
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the model
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Import the capillary model from a toml file
!
! Reads the capillary model from the table `tomlName` of a toml file.
!
! 1. It reads the toml file, given either as an open `afile` or by its
!    `filename`. `afile` must be open with read access.
! 2. It gets the table `tomlName` of the file.
! 3. If `printToml` is true, it prints the table.
! 4. It calls `ImportFromToml` with the table, that is the
!    `ImportFromToml1` of the concrete model.
!
! The concrete models inherit this routine. For example, with the table
! `[gardner]` of a file, a `GardnerModel_` gets the same name and
! parameters as from `ImportFromToml1` with that table.
!
! In a debug build, a missing table `tomlName` raises an error and
! leaves `obj` unchanged. A release build does not check it.
!
! Changes:
!
!   - 2026-12-20: The routine reads the model. Before, it did nothing and
!     the concrete models had the same unfinished routine (#1262).
!
! Examples
!
! - [test 2](|classes|CapillaryModel/examples/ImportFromToml_test_2.F90)
!   Gardner and van Genuchten-Mualem models, `filename`, `afile` and
!   `printToml`
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the model
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file that is already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the table `tomlName`; default false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Write the capillary model to an HDF5 file
!
! Writes these datasets under `group`:
!
! - `StringR0/name`: the name of the model, if it has one,
! - `IntR0/totalParameters`: the number of parameters,
! - `RealR1/params`: the parameters, if there are any.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Export_test_1.F90)
!
! See also: [[AbstractCapillaryModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
    !! capillary model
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
! summary: Read the capillary model from an HDF5 file
!
! Reads the datasets that [[AbstractCapillaryModel_:Export]] wrote under
! `group` and calls [[AbstractCapillaryModel_:Initiate]], so the old
! data of `obj` are replaced. The type of `obj` must be the type that was
! exported; [[CapillaryModelFactory]] creates it from its class name.
!
! Examples
!
! - [test 1](|classes|CapillaryModel/examples/Export_test_1.F90)
!
! See also: [[AbstractCapillaryModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
    !! capillary model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Import
END INTERFACE

END MODULE AbstractCapillaryModel_Class
