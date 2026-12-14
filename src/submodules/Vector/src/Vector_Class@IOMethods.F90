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

SUBMODULE(Vector_Class) IOMethods
USE Display_Method, ONLY: Display
USE DOF_Method, ONLY: DOF_Display => Display
USE GlobalData, ONLY: stdout
USE InputUtility, ONLY: Input
USE RealVector_Method, ONLY: RealVector_Display => Display

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Vector_Class@IOMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Display()"
#endif
INTEGER(I4B) :: unitNo0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

unitNo0 = Input(option=unitNo, default=stdout)
IF (LEN_TRIM(msg) .NE. 0) WRITE (unitNo0, "(A)") "# "//TRIM(msg)
IF (obj%isInitiated) THEN
  WRITE (unitNo0, "(A)") "# isInitiated : TRUE"
ELSE
  WRITE (unitNo0, "(A)") "# isInitiated : FALSE"
END IF
CALL Display(obj%tSize, "# tSize : ", unitNo=unitNo0)
CALL RealVector_Display(obj%realVec, "# realVec : ", unitNo=unitNo0)
CALL DOF_Display(obj%dof, "# dof : ", unitNo=unitNo0)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_Display

END SUBMODULE IOMethods
