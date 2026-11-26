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
! summary: Set methods of AbstractInfinitesimalStrainModel_

SUBMODULE(AbstractInfinitesimalStrainModel_Class) SetMethods
USE Display_Method, ONLY: ToString
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractInfinitesimalStrainModel_Class@SetMethods"
#endif

CONTAINS
!----------------------------------------------------------------------------
!                                                      ReallocateDefaultProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReallocateDefaultProps
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReallocateDefaultProps()"
#endif

INTEGER(I4B) :: np, nold
REAL(DFP), ALLOCATABLE :: old(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

np = obj%GetTotalProps()

! Reallocate sets every entry to zero, so the values that are already set
! are copied back
IF (ALLOCATED(obj%defaultProps)) old = obj%defaultProps
CALL Reallocate(obj%defaultProps, np)

IF (ALLOCATED(old)) THEN
  nold = MIN(np, SIZE(old))
  obj%defaultProps(1:nold) = old(1:nold)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReallocateDefaultProps

!----------------------------------------------------------------------------
!                                                             SetDefaultProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetDefaultProps
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetDefaultProps()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = SIZE(props) .EQ. obj%GetTotalProps()
CALL AssertError1(isok, myName, "SIZE(props) should be GetTotalProps().")
#endif

obj%defaultProps = props

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetDefaultProps

!----------------------------------------------------------------------------
!                                                                     SetData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%SetDefaultProps(props=DATA)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetData

!----------------------------------------------------------------------------
!                                                            SetInputPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetInputPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetInputPropName()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = obj%GetTotalInputs()

#ifdef DEBUG_VER
isok = indx .GE. 1 .AND. indx .LE. tsize
CALL AssertError1(isok, myName, "indx should be in 1 to GetTotalInputs().")
#endif

! names of another number of inputs are not kept
IF (ALLOCATED(obj%inputPropName)) THEN
  IF (SIZE(obj%inputPropName) .NE. tsize) DEALLOCATE (obj%inputPropName)
END IF

IF (.NOT. ALLOCATED(obj%inputPropName)) THEN
  ALLOCATE (obj%inputPropName(tsize))
  DO ii = 1, tsize
    obj%inputPropName(ii) = ""
  END DO
END IF

obj%inputPropName(indx) = name

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetInputPropName

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
