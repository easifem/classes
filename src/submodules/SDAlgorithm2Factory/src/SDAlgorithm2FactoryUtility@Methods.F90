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

SUBMODULE(SDAlgorithm2FactoryUtility) Methods
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE SequentialSolveSDAlgorithm2_Class, ONLY: SequentialSolveSDAlgorithm2_
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE TomlUtility, ONLY: GetValue

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "SDAlgorithm2FactoryUtility@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                        SDAlgorithm2Factory1
!----------------------------------------------------------------------------

MODULE PROCEDURE SDAlgorithm2Factory1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SDAlgorithm2Factory1()"
#endif

TYPE(String) :: name
LOGICAL(LGT) :: isFound
INTEGER(I4B) :: stat, origin
CHARACTER(*), PARAMETER :: default_value = "NEWM"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, key="methodName", VALUE=name, &
              default_value=default_value, origin=origin, stat=stat, &
              isFound=isFound)

#ifdef DEBUG_VER
IF (.NOT. isFound) THEN
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'methodName not found in toml, using default '// &
                    'value='//default_value)
END IF
#endif

ans => SDAlgorithm2Factory(name=name%chars())

name = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE SDAlgorithm2Factory1

!----------------------------------------------------------------------------
!                                                        SDAlgorithm2Factory2
!----------------------------------------------------------------------------

MODULE PROCEDURE SDAlgorithm2Factory2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SDAlgorithm2Factory2()"
#endif

CHARACTER(4) :: name0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the assignment keeps the first four characters and pads a shorter
! name with blanks, so it never reads past the end of name
name0 = name
name0 = UpperCase(name0)

ans => NULL()

SELECT CASE (name0)
CASE ("NEWM", "TRAP", "HHTA", "GENA", "GENE", "COLL", "HOUB")
  ALLOCATE (SingleSolveSDAlgorithm2_ :: ans)
CASE ("BATH", "GAMM", "GBAT", "BETA", "BBAT", "RHOB", "RBAT", "SDIR", &
      "TRBD", "RK4", "BUTC")
  ALLOCATE (SequentialSolveSDAlgorithm2_ :: ans)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown method name "'//name// &
                    '", it should be Newmark, Trapezoidal, HHTAlpha, '// &
                    'GeneralizedAlpha, Collocation, Houbolt, Bathe, '// &
                    'SDIRK2, SDIRK3, TRBDF2, RK4 or ButcherTableau')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE SDAlgorithm2Factory2

END SUBMODULE Methods
