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

SUBMODULE(GardnerModel_Class) Methods
USE TomlUtility, ONLY: GetValue
USE tomlf, ONLY: toml_get => get_value
#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GardnerModel_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetSaturation
!----------------------------------------------------------------------------

PURE SUBROUTINE SwKrwModel(pe, pg, smin, smax, suction, sw, krw)
  REAL(DFP), INTENT(IN) :: pe, pg, smin, smax, suction
  REAL(DFP), INTENT(OUT) :: sw, krw
  !! internal variables
  REAL(DFP) :: swe, areal

  areal = (pe - suction) / pg
  IF (areal .GT. math%zero) THEN
    swe = math%one
  ELSE
    swe = EXP(areal)
  END IF

  sw = (smax - smin) * swe + smin
  krw = swe
END SUBROUTINE SwKrwModel

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetValue1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetValue1()"
#endif

REAL(DFP) :: areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
IF (SIZE(params) .LT. 4) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: SIZE(params) = '// &
                    ToString(SIZE(params))//' is smaller than 4, '// &
                    'the number of parameters of the Gardner model')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

IF (isSuction) THEN
  areal = suction
ELSE
  areal = -suction
END IF

CALL SwKrwModel(pe=params(1), pg=params(2), smin=params(3), smax=params(4), &
                suction=areal, sw=sw, krw=krw)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetValue1

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetValue2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetValue2()"
#endif

INTEGER(I4B) :: tsize, ii
REAL(DFP) :: areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
IF (SIZE(params) .LT. 4) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: SIZE(params) = '// &
                    ToString(SIZE(params))//' is smaller than 4, '// &
                    'the number of parameters of the Gardner model')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

tsize = SIZE(suction)

IF (isSuction) THEN
  DO ii = 1, tsize
    CALL SwKrwModel(pe=params(1), pg=params(2), smin=params(3), &
                    smax=params(4), suction=suction(ii), &
                    sw=sw(ii), krw=krw(ii))
  END DO
ELSE
  DO ii = 1, tsize
    areal = -suction(ii)
    CALL SwKrwModel(pe=params(1), pg=params(2), smin=params(3), &
                    smax=params(4), suction=areal, &
                    sw=sw(ii), krw=krw(ii))
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetValue2

!----------------------------------------------------------------------------
!                                                               SetParamNames
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParamNames
obj%paramNames(1) = "pe"
obj%paramNames(2) = "pg"
obj%paramNames(3) = "smin"
obj%paramNames(4) = "smax"
END PROCEDURE obj_SetParamNames

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

INTEGER(I4B) :: ii, origin, stat
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%name = "Gardner"
obj%totalParameters = 4_I4B
CALL obj%SetParamNames()

DO ii = 1, obj%totalParameters

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading '//TRIM(obj%paramNames(ii))//" ...")
#endif

  CALL GetValue(table=table, &
                key=TRIM(obj%paramNames(ii)), &
                VALUE=obj%params(ii), &
                default_value=math%zero, &
                isFound=isok, &
                origin=origin, &
                stat=stat)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
                    TRIM(obj%paramNames(ii))// &
                    " is not found in the toml table.")
#endif
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  '[WIP ERROR] :: This routine is under development')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

