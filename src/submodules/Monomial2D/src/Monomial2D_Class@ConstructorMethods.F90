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

! The elemental procedures of this submodule are pure, so they cannot
! raise the [START] and [END] debug messages.

SUBMODULE(Monomial2D_Class) ConstructorMethods
USE AbstractBasis_Class, ONLY: AbstractBasis2DDeallocate
USE HashingUtility, ONLY: StringToUID

#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "Monomial2D_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractBasis2DDeallocate(obj)
obj%n1 = -1
obj%n2 = -1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
TYPE(String) :: astr

obj%n1 = n1
obj%n2 = n2
obj%varname(1) = TRIM(varname1)
obj%varname(2) = TRIM(varname2)
astr = obj%GetStringForUID()
obj%uid = StringToUID(astr%chars())
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
INTEGER(I4B) :: n1, n2
TYPE(String) :: varname1, varname2

n1 = f1%GetDegree()
n2 = f2%GetDegree()
varname1 = f1%GetVarname()
varname2 = f2%GetVarname()

CALL obj%Initiate(n1=n1, n2=n2, varname1=varname1%chars(), &
                  varname2=varname2%chars())
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                Monomial2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Monomial2D1
CALL ans%Initiate(n1=n1, n2=n2, varname1=varname1, varname2=varname2)
END PROCEDURE obj_Monomial2D1

!----------------------------------------------------------------------------
!                                                                Monomial2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Monomial2D2
CALL ans%Initiate(f1=f1, f2=f2)
END PROCEDURE obj_Monomial2D2

!----------------------------------------------------------------------------
!                                                        Monomial2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Monomial2D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Monomial2D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (Monomial2D_ :: ans)
CALL ans%Initiate(n1=n1, n2=n2, varname1=varname1, varname2=varname2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Monomial2D_Pointer1

!----------------------------------------------------------------------------
!                                                        Monomial2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Monomial2D_Pointer2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Monomial2D_Pointer2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (Monomial2D_ :: ans)
CALL ans%Initiate(f1=f1, f2=f2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Monomial2D_Pointer2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods
