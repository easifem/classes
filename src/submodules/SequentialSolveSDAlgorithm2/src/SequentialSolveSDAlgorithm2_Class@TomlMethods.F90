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

SUBMODULE(SequentialSolveSDAlgorithm2_Class) TomlMethods
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2ImportFromToml
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE tomlf, ONLY: toml_get => get_value
USE TomlUtility, ONLY: GetValue

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "SequentialSolveSDAlgorithm2_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ReadOptionalReal
!----------------------------------------------------------------------------

! val is allocated only if key is in node

SUBROUTINE ReadOptionalReal(node, key, val)
  TYPE(toml_table), INTENT(INOUT) :: node
  !! sub table of the method
  CHARACTER(*), INTENT(IN) :: key
  !! key in the sub table
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: val
  !! value, allocated only if the key is found

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadOptionalReal()"
#endif

  REAL(DFP) :: areal
  INTEGER(I4B) :: origin, stat
  LOGICAL(LGT) :: isFound

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=node, key=key, VALUE=areal, &
                default_value=math%zero, origin=origin, stat=stat, &
                isFound=isFound)
  IF (isFound) val = areal

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadOptionalReal

!----------------------------------------------------------------------------
!                                                   BatheMethodImportFromToml
!----------------------------------------------------------------------------

! Only the parameters present in the table are passed to BatheMethod, so
! they choose the variant. An unallocated actual argument is an absent
! optional argument.

SUBROUTINE BatheMethodImportFromToml(obj, table, astr, aname)
  CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(IN) :: astr
  !! methodName, the name of the sub table
  CHARACTER(*), INTENT(IN) :: aname
  !! first four letters of methodName in upper case

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "BatheMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat
  REAL(DFP), ALLOCATABLE :: splittingRatio, rhoInf, beta1, beta2

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  IF (ASSOCIATED(node)) THEN
    CALL ReadOptionalReal(node, "splittingRatio", splittingRatio)
    IF (.NOT. ALLOCATED(splittingRatio)) THEN
      CALL ReadOptionalReal(node, "gamma", splittingRatio)
    END IF
    CALL ReadOptionalReal(node, "rhoInf", rhoInf)
    CALL ReadOptionalReal(node, "beta1", beta1)
    CALL ReadOptionalReal(node, "beta2", beta2)
  END IF

  ! the name of a variant chooses it also without its parameters
  SELECT CASE (aname)
  CASE ("RHOB", "RBAT")
    IF (.NOT. ALLOCATED(rhoInf)) rhoInf = math%zero
  CASE ("BETA", "BBAT")
    IF (.NOT. (ALLOCATED(beta1) .OR. ALLOCATED(beta2))) THEN
      beta1 = math%one / 3.0_DFP
    END IF
  CASE DEFAULT
    ! the parameters in the table choose the variant
  END SELECT

  CALL obj%BatheMethod(splittingRatio=splittingRatio, rhoInf=rhoInf, &
                       beta1=beta1, beta2=beta2)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE BatheMethodImportFromToml

!----------------------------------------------------------------------------
!                                          ButcherTableauMethodImportFromToml
!----------------------------------------------------------------------------

! Read a, b and the optional c, abar and bbar from the sub table and
! choose the method

SUBROUTINE ButcherTableauMethodImportFromToml(obj, table, astr)
  CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(IN) :: astr
  !! methodName, the name of the sub table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = &
    "ButcherTableauMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat
  LOGICAL(LGT) :: isFoundA, isFoundB, isFoundC, isFoundAbar, isFoundBbar
  REAL(DFP), ALLOCATABLE :: a(:, :), b(:), c(:), abar(:, :), bbar(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isFoundA = math%no
  isFoundB = math%no
  isFoundC = math%no
  isFoundAbar = math%no
  isFoundBbar = math%no

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="a", VALUE=a, origin=origin, &
                  stat=stat, isFound=isFoundA)
    CALL GetValue(table=node, key="b", VALUE=b, origin=origin, &
                  stat=stat, isFound=isFoundB)
    CALL GetValue(table=node, key="c", VALUE=c, origin=origin, &
                  stat=stat, isFound=isFoundC)
    CALL GetValue(table=node, key="abar", VALUE=abar, origin=origin, &
                  stat=stat, isFound=isFoundAbar)
    CALL GetValue(table=node, key="bbar", VALUE=bbar, origin=origin, &
                  stat=stat, isFound=isFoundBbar)
  END IF

  ! a key that is not found gives an argument that is not present
  IF (.NOT. isFoundC .AND. ALLOCATED(c)) DEALLOCATE (c)
  IF (.NOT. isFoundAbar .AND. ALLOCATED(abar)) DEALLOCATE (abar)
  IF (.NOT. isFoundBbar .AND. ALLOCATED(bbar)) DEALLOCATE (bbar)

#ifdef DEBUG_VER
  IF (.NOT. (isFoundA .AND. isFoundB)) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: the table ['//astr%chars()// &
                      '] must give a and b of the Butcher tableau')
  END IF
#endif

  IF (isFoundA .AND. isFoundB) THEN
    CALL obj%ButcherTableauMethod(a=a, b=b, c=c, abar=abar, bbar=bbar)
  END IF

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ButcherTableauMethodImportFromToml

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

INTEGER(I4B) :: origin, stat
LOGICAL(LGT) :: isFound
TYPE(String) :: astr
CHARACTER(16) :: aname
CHARACTER(4) :: aname4

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

CALL GetValue(table=table, key="methodName", VALUE=astr, &
              default_value="Bathe", origin=origin, stat=stat, &
              isFound=isFound)

#ifdef DEBUG_VER
CALL AssertError1(isFound, myName, &
                  'cannot find methodName in the toml table; it gives '// &
                  'the name of the method')
#endif

! the assignments cut or pad the name
aname = astr%chars()
aname = UpperCase(aname)
aname4 = aname(1:4)

SELECT CASE (aname4)

CASE ("BATH", "GAMM", "GBAT", "BETA", "BBAT", "RHOB", "RBAT")
  CALL BatheMethodImportFromToml(obj, table, astr, aname4)

CASE ("BUTC")
  CALL ButcherTableauMethodImportFromToml(obj, table, astr)

CASE DEFAULT
  SELECT CASE (aname)
  CASE ("SDIRK2", "SDIRK3", "TRBDF2", "RK4")
    CALL obj%RungeKuttaMethod(name=aname)

  CASE DEFAULT
#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: unknown methodName "'// &
                      astr%chars()//'", it should be Bathe, SDIRK2, '// &
                      'SDIRK3, TRBDF2, RK4 or ButcherTableau')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
#endif
  END SELECT

END SELECT

astr = ""

CALL AbstractSingleStepSDAlgorithm2ImportFromToml(obj=obj, table=table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
