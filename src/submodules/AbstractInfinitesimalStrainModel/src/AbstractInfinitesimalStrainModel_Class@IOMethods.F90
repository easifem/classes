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

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Input and output methods of AbstractInfinitesimalStrainModel_

SUBMODULE(AbstractInfinitesimalStrainModel_Class) IOMethods
USE AbstractSolidMechanicsModel_Class, ONLY: &
  AbstractSolidMechanicsModelDisplay
USE Display_Method, ONLY: Display
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractInfinitesimalStrainModel_Class@IOMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: ii
REAL(DFP), ALLOCATABLE :: props(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! message, name and plane flags
CALL AbstractSolidMechanicsModelDisplay(obj=obj, msg=msg, unitNo=unitNo)

props = obj%GetDefaultProps()
DO ii = 1, SIZE(props)
  CALL Display(props(ii), obj%GetPropName(ii)//": ", unitNo=unitNo)
END DO

IF (ALLOCATED(obj%inputPropName)) THEN
  DO ii = 1, SIZE(obj%inputPropName)
    CALL Display(obj%GetInputName(ii)//"Name: "// &
                 obj%inputPropName(ii)%chars(), unitNo=unitNo)
  END DO
END IF

CALL Display(obj%GetTotalInternal(), "totalInternal: ", unitNo=unitNo)

IF (SIZE(props) .GT. 0) THEN
  CALL Display(obj%IsTangentSymmetric(props=props), &
               "isTangentSymmetric: ", unitNo=unitNo)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

END SUBMODULE IOMethods
