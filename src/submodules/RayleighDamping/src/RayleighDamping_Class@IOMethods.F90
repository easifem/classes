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

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Implementation of the display and hdf5 methods of
!   RayleighDamping_
!
! The group of `Export` holds the field `coeff` (alpha in row 1, beta in
! row 2, `MeshField_%Export`). `IMPORT` reads it back without checking
! it against the toml file.

SUBMODULE(RayleighDamping_Class) IOMethods
USE Display_Method, ONLY: Display
USE ExceptionHandler_Class, ONLY: e

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "RayleighDamping_Class@IOMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: imat, ispec
CHARACTER(:), ALLOCATABLE :: form

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitNo=unitNo)
CALL Display(obj%isDamped, "isActive: ", unitNo=unitNo)
IF (.NOT. obj%isDamped) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

IF (ANY(obj%spec(:)%isRatio)) THEN
  CALL Display(obj%omega / math%two_pi, "frequency band f1, f2 (Hz): ", &
               unitNo=unitNo)
END IF

mat_loop: DO imat = 1, SIZE(obj%matSpec)
  ispec = obj%matSpec(imat)
  IF (ispec .EQ. 0) THEN
    CALL Display(obj%matName(imat)%chars()//": no damping", unitNo=unitNo)
    CYCLE mat_loop
  END IF

  form = "alpha, beta"
  IF (obj%spec(ispec)%isRatio) form = "dampingRatio"
  CALL Display(obj%matName(imat)%chars()//": spec "// &
               obj%spec(ispec)%name%chars()//", "//form, unitNo=unitNo)
  CALL Display(obj%spec(ispec)%isVarying, "  varies in space: ", &
               unitNo=unitNo)
END DO mat_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%coeff%IsInitiated()
CALL AssertError1(isok, myName, "call Initiate first.")
#endif

CALL obj%coeff%Export(hdf5=hdf5, group=GroupPath(group)//"coeff")

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                     IMPORT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%IsActive(), myName, "call ImportFromToml first; "// &
                  "it must find Rayleigh damping.")
#endif

CALL obj%coeff%DEALLOCATE()
CALL obj%coeff%IMPORT(hdf5=hdf5, group=GroupPath(group)//"coeff", &
                      mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                  GroupPath
!----------------------------------------------------------------------------

!> group with a final "/"

FUNCTION GroupPath(group) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: group
  CHARACTER(:), ALLOCATABLE :: ans

  ans = TRIM(group)
  IF (LEN(ans) .EQ. 0) THEN
    ans = "/"
  ELSE IF (ans(LEN(ans):LEN(ans)) .NE. "/") THEN
    ans = ans//"/"
  END IF
END FUNCTION GroupPath

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods
