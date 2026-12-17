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

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Toml methods of SDAlgorithm1_

SUBMODULE(SDAlgorithm1_Class) TomlMethods
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: stdout
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_serialize
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "SDAlgorithm1_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                  AlphaMethodImportFromToml
!----------------------------------------------------------------------------

! Read the sub table astr (for example [timeIntegration.alphaMethod]) and
! set the parameters of the alpha method. A missing table or key gives
! the default alpha = 0.5.

SUBROUTINE AlphaMethodImportFromToml(obj, table, astr, origin, stat)
  CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(IN) :: astr
  !! name of the sub table, the value of methodName
  INTEGER(I4B), INTENT(INOUT) :: origin
  !! origin of the last value read
  INTEGER(I4B), INTENT(INOUT) :: stat
  !! status of the last read

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AlphaMethodImportFromToml()"
#endif
  LOGICAL(LGT) :: isok
  TYPE(toml_table), POINTER :: node
  REAL(DFP) :: alpha
  REAL(DFP), PARAMETER :: default_alpha = 0.5_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  alpha = default_alpha

  isok = ASSOCIATED(node)
  IF (isok) THEN
    CALL GetValue(table=node, key="alpha", VALUE=alpha, &
                  default_value=default_alpha, origin=origin, stat=stat)
  END IF

  CALL obj%AlphaMethod(alpha=alpha)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AlphaMethodImportFromToml

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

INTEGER(I4B) :: origin, stat
LOGICAL(LGT) :: found
TYPE(String) :: astr
REAL(DFP) :: dt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

CALL GetValue(table=table, key="methodName", VALUE=astr, &
              default_value="alphaMethod", origin=origin, stat=stat)

! the assignment cuts or pads the name to four characters
obj%name = UpperCase(astr%chars())

SELECT CASE (obj%name)

CASE ("ALPH")
  CALL AlphaMethodImportFromToml(obj=obj, table=table, astr=astr, &
                                 origin=origin, stat=stat)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    'unknown methodName '//astr%chars()// &
                    ', it should be alphaMethod')
#endif

END SELECT

CALL GetValue(table=table, key="forceEvaluation", VALUE=astr, &
              default_value="interpolate", origin=origin, stat=stat)
CALL obj%SetForceEvaluation(astr%chars())

CALL GetValue(table=table, key="dt", VALUE=dt, &
              default_value=math%zero, origin=origin, stat=stat, &
              isfound=found)
IF (found) CALL obj%Initiate(dt=dt)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
LOGICAL(LGT) :: isok
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              stat=stat)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  'following error occurred while reading the toml file :: &
                  &cannot find ['//tomlName//"] table in config.")
#endif

CALL obj%ImportFromToml(table=node)

#ifdef DEBUG_VER
isok = PRESENT(printToml)
IF (isok) THEN
  CALL Display(toml_serialize(node), "toml config = "//CHAR_LF, &
               unitNo=stdout)
END IF
#endif

node => NULL()
DEALLOCATE (table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
