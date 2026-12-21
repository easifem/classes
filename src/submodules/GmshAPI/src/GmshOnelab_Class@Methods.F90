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

SUBMODULE(GmshOnelab_Class) Methods
USE ExceptionHandler_Class, ONLY: e
USE ReallocateUtility, ONLY: Reallocate

USE GmshBasicInterface, ONLY: GMSH_API_MAX_STR_LEN
USE GmshOnelabInterface, ONLY: GmshOnelabSet
USE GmshOnelabInterface, ONLY: GmshOnelabGetNumber
USE GmshOnelabInterface, ONLY: GmshOnelabSetString
USE GmshOnelabInterface, ONLY: GmshOnelabGetString
USE GmshUtility, ONLY: GmshFree

USE CInterface, ONLY: C_PTR_TO_REAL_VEC
USE CInterface, ONLY: C2Fortran

USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_SIZE_T

IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName = "GmshOnelab_Class"
INTEGER(C_INT) :: ierr
INTEGER(I4B), PARAMETER :: maxStrLen = GMSH_API_MAX_STR_LEN

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                     Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set()"
#endif
CHARACTER(:), ALLOCATABLE, TARGET :: data_, format_
TYPE(C_PTR) :: format_ptr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

data_ = TRIM(DATA)//C_NULL_CHAR
isok = PRESENT(FORMAT)

IF (isok) THEN
  format_ = TRIM(FORMAT)//C_NULL_CHAR
ELSE
  format_ = "json"//C_NULL_CHAR
END IF

format_ptr = C_LOC(format_)
CALL GmshOnelabSet(C_LOC(data_), format_ptr, ierr)
ans = INT(ierr, I4B)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get()"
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
END PROCEDURE obj_Get

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNumber
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetNumber()"
#endif
TYPE(C_PTR) :: cptr
INTEGER(C_SIZE_T) :: value_n_
CHARACTER(:), ALLOCATABLE, TARGET :: name_
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

name_ = TRIM(name)//C_NULL_CHAR

CALL GmshOnelabGetNumber(C_LOC(name_), cptr, value_n_, ierr)

CALL Reallocate(VALUE, INT(value_n_, I4B))

isok = PRESENT(value_n)
IF (isok) value_n = INT(value_n_, kind=I4B)

CALL C_PTR_TO_REAL_VEC(cptr=cptr, vec=VALUE)
CALL GmshFree(cptr)
ans = INT(ierr, I4B)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetNumber

!----------------------------------------------------------------------------
!                                                                  SetString
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetString
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetString()"
#endif
CHARACTER(:), ALLOCATABLE, TARGET :: name_
CHARACTER(:), ALLOCATABLE, TARGET :: value_

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

name_ = TRIM(name)//C_NULL_CHAR
value_ = TRIM(VALUE)//C_NULL_CHAR

! Gmsh takes an array of strings and its size; here it has one string
CALL GmshOnelabSetString(C_LOC(name_), C_LOC(value_), 1_C_SIZE_T, ierr)

ans = INT(ierr, I4B)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetString

!----------------------------------------------------------------------------
!                                                                 GetString
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetString
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetString()"
#endif
TYPE(C_PTR) :: ptrValue
TYPE(C_PTR), POINTER :: ptrs(:)
CHARACTER(maxStrLen) :: value0
CHARACTER(:), ALLOCATABLE, TARGET :: name_
INTEGER(C_SIZE_T) :: value_n_, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

name_ = TRIM(name)//C_NULL_CHAR

ptrValue = C_NULL_PTR
value_n_ = 0
CALL GmshOnelabGetString(C_LOC(name_), ptrValue, value_n_, ierr)

ans = INT(ierr, I4B)

! Gmsh returns an array of value_n_ strings; return the first one.
! Gmsh allocates the strings and the array; free them after the copy.
VALUE = ""
IF (value_n_ .GT. 0 .AND. C_ASSOCIATED(ptrValue)) THEN
  CALL C_F_POINTER(ptrValue, ptrs, [value_n_])
  CALL C2Fortran(C_String=ptrs(1), F_STRING=value0)
  VALUE = TRIM(value0)
  DO ii = 1, value_n_
    CALL GmshFree(ptrs(ii))
  END DO
END IF
CALL GmshFree(ptrValue)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetString

!----------------------------------------------------------------------------
!                                                            Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
