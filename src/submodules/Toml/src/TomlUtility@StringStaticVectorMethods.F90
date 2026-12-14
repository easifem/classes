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

SUBMODULE(TomlUtility) StringStaticVectorMethods
USE Display_Method, ONLY: ToString, Display
USE String_Class, ONLY: StringReallocate => Reallocate
USE tomlf, ONLY: toml_error, &
                 toml_load, &
                 toml_parser_config, &
                 toml_serialize, &
                 toml_get => get_value, &
                 toml_len => len, &
                 toml_context, &
                 toml_terminal, &
                 toml_load, &
                 toml_array, &
                 toml_stat
USE BaseType, ONLY: math => TypeMathOpt

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE GetValue_String_r1_static
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetValue_String_r1_static()"
#endif

INTEGER(I4B) :: origin0, stat0
LOGICAL(LGT) :: isFound0, isScalar0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(origin)) origin0 = origin
IF (PRESENT(stat)) stat0 = stat
isFound0 = math%no

! the following call get value from the toml array
IF (.NOT. isFound0) &
  CALL GetVectorValue1(table, key, VALUE, origin0, stat0, isFound0, &
                       isScalar0, tsize)

! if the above routine failed then we try to read the
! single value by using the following call
IF (.NOT. isFound0) &
  CALL GetVectorValue2(table, key, VALUE, origin0, stat0, isFound0, &
                       isScalar0, tsize)

IF (PRESENT(origin)) origin = origin0
IF (PRESENT(stat)) stat = stat0
IF (PRESENT(isFound)) isFound = isFound0
IF (PRESENT(isScalar)) isScalar = isScalar0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE GetValue_String_r1_static

!----------------------------------------------------------------------------
!                                                             GetVectorValue1
!----------------------------------------------------------------------------

! READ from TOML array
! try to read from the toml array
! the data is given in toml file itself as toml array
SUBROUTINE GetVectorValue1(table, key, VALUE, origin, stat, isFound, &
                           isScalar, tsize)
  TYPE(toml_table), INTENT(INOUT) :: table
  CHARACTER(*), INTENT(IN) :: key
  TYPE(String), INTENT(INOUT) :: VALUE(:)
  INTEGER(I4B), INTENT(INOUT) :: origin
  INTEGER(I4B), INTENT(INOUT) :: stat
  LOGICAL(LGT), INTENT(INOUT) :: isFound
  LOGICAL(LGT), INTENT(INOUT) :: isScalar
  INTEGER(I4B), INTENT(OUT) :: tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetVectorValue1()"
#endif
  TYPE(toml_array), POINTER :: array
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: astr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isFound = math%no
  isScalar = math%no
  tsize = 0

  array => NULL()
  CALL toml_get(table, key, array, origin=origin, stat=stat, &
                requested=math%no)

  isok = ASSOCIATED(array)

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  tsize = toml_len(array)
  isFound = math%yes

#ifdef DEBUG_VER
  CALL AssertError3(tsize, SIZE(VALUE), myName, &
                    "VALUE is too small for key "//key// &
                    ", a=size of toml array, b=SIZE(VALUE)")
#endif

  DO ii = 1, tsize
    CALL toml_get(array, ii, astr)
    VALUE(ii) = astr
  END DO

  astr = ""

  NULLIFY (array)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetVectorValue1

!----------------------------------------------------------------------------
!                                                            GetVectorValue2
!----------------------------------------------------------------------------

SUBROUTINE GetVectorValue2(table, key, VALUE, origin, stat, isFound, &
                           isScalar, tsize)
  TYPE(toml_table), INTENT(INOUT) :: table
  CHARACTER(*), INTENT(IN) :: key
  TYPE(String), INTENT(INOUT) :: VALUE(:)
  INTEGER(I4B), INTENT(INOUT) :: origin
  INTEGER(I4B), INTENT(INOUT) :: stat
  LOGICAL(LGT), INTENT(INOUT) :: isFound
  LOGICAL(LGT), INTENT(INOUT) :: isScalar
  INTEGER(I4B), INTENT(OUT) :: tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetVectorValue2()"
#endif
  CHARACTER(:), ALLOCATABLE :: astr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL toml_get(table, key, astr, origin=origin, stat=stat)

  isFound = stat .EQ. toml_stat%success
  isScalar = math%no
  tsize = 0

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  CALL AssertError3(math%one_i, SIZE(VALUE), myName, &
                    "VALUE is too small for key "//key// &
                    ", a=1, b=SIZE(VALUE)")
#endif

  VALUE(1) = astr
  tsize = 1
  isScalar = math%yes
  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetVectorValue2

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE StringStaticVectorMethods

