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

SUBMODULE(AbstractFunction_Class) Methods
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractFunction_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                              Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Deallocate

!----------------------------------------------------------------------------
!                                                              Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Deallocate1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFunctionDeallocate(obj)
obj%varname = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Deallocate1

!----------------------------------------------------------------------------
!                                                              Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Deallocate2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFunctionDeallocate(obj)
obj%varname(1) = ""
obj%varname(2) = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Deallocate2

!----------------------------------------------------------------------------
!                                                              Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Deallocate3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFunctionDeallocate(obj)
obj%varname(1) = ""
obj%varname(2) = ""
obj%varname(3) = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Deallocate3

!----------------------------------------------------------------------------
!                                                              Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_DeallocateN
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_DeallocateN()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFunctionDeallocate(obj)
IF (ALLOCATED(obj%varname)) DEALLOCATE (obj%varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_DeallocateN

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

! The GetVarName functions are pure, so they cannot raise debug messages.

MODULE PROCEDURE func_GetVarName1
ans = obj%varname
END PROCEDURE func_GetVarName1

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetVarName2
ans(1) = obj%varname(1)
ans(2) = obj%varname(2)
END PROCEDURE func_GetVarName2

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetVarName3
ans(1) = obj%varname(1)
ans(2) = obj%varname(2)
ans(3) = obj%varname(3)
END PROCEDURE func_GetVarName3

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetVarNameN
INTEGER(I4B) :: ii, n

IF (ALLOCATED(obj%varname)) THEN
  n = SIZE(obj%varname)
  ALLOCATE (ans(n))
  DO ii = 1, n
    ans(ii) = obj%varname(ii)
  END DO
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE func_GetVarNameN

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
