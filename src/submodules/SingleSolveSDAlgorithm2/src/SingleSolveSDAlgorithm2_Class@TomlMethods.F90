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

SUBMODULE(SingleSolveSDAlgorithm2_Class) TomlMethods
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2ImportFromToml
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE tomlf, ONLY: toml_get => get_value
USE TomlUtility, ONLY: GetValue

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "SingleSolveSDAlgorithm2_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                             NewmarkBetaMethodImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE NewmarkBetaMethodImportFromToml(obj, table, astr, origin, stat)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(INOUT) :: astr
  !! methodName, the name of the sub table
  INTEGER(I4B), INTENT(INOUT) :: origin, stat
  !! position and status of the toml reader

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "NewmarkBetaMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  REAL(DFP) :: beta, gamma
  REAL(DFP), PARAMETER :: default_beta = 0.25_DFP, &
                          default_gamma = math%half

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  beta = default_beta
  gamma = default_gamma

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="beta", VALUE=beta, &
                  default_value=default_beta, origin=origin, stat=stat)
    CALL GetValue(table=node, key="gamma", VALUE=gamma, &
                  default_value=default_gamma, origin=origin, stat=stat)
  END IF

  CALL obj%NewmarkBetaMethod(beta=beta, gamma=gamma)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE NewmarkBetaMethodImportFromToml

!----------------------------------------------------------------------------
!                                                HHTAlphaMethodImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE HHTAlphaMethodImportFromToml(obj, table, astr, origin, stat)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(INOUT) :: astr
  !! methodName, the name of the sub table
  INTEGER(I4B), INTENT(INOUT) :: origin, stat
  !! position and status of the toml reader

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "HHTAlphaMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  REAL(DFP) :: alpha, beta, gamma, default_beta, default_gamma
  REAL(DFP), PARAMETER :: default_alpha = -0.30_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  alpha = default_alpha

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="alpha", VALUE=alpha, &
                  default_value=default_alpha, origin=origin, stat=stat)
  END IF

  ! the defaults of beta and gamma follow the alpha that was read
  default_beta = (math%one - alpha)**2 * 0.25_DFP
  default_gamma = (math%one - math%two * alpha) * math%half
  beta = default_beta
  gamma = default_gamma

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="beta", VALUE=beta, &
                  default_value=default_beta, origin=origin, stat=stat)
    CALL GetValue(table=node, key="gamma", VALUE=gamma, &
                  default_value=default_gamma, origin=origin, stat=stat)
  END IF

  CALL obj%HHTAlphaMethod(alpha=alpha, beta=beta, gamma=gamma)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE HHTAlphaMethodImportFromToml

!----------------------------------------------------------------------------
!                                        GeneralizedAlphaMethodImportFromToml
!----------------------------------------------------------------------------

! Only the parameters present in the table are passed to
! GeneralizedAlphaMethod, so its defaults apply to the missing ones. An
! unallocated actual argument is an absent optional argument.

SUBROUTINE GeneralizedAlphaMethodImportFromToml(obj, table, astr, origin, &
                                                stat)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(INOUT) :: astr
  !! methodName, the name of the sub table
  INTEGER(I4B), INTENT(INOUT) :: origin, stat
  !! position and status of the toml reader

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = &
    "GeneralizedAlphaMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  REAL(DFP), ALLOCATABLE :: rhoInf, alphaM, alphaF, beta, gamma

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  IF (ASSOCIATED(node)) THEN
    CALL ReadOptional("rhoInf", rhoInf)
    CALL ReadOptional("alphaM", alphaM)
    CALL ReadOptional("alphaF", alphaF)
    CALL ReadOptional("beta", beta)
    CALL ReadOptional("gamma", gamma)
  END IF

  CALL obj%GeneralizedAlphaMethod(rhoInf=rhoInf, alphaM=alphaM, &
                                  alphaF=alphaF, beta=beta, gamma=gamma)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  ! val is allocated only if key is in node
  SUBROUTINE ReadOptional(key, val)
    CHARACTER(*), INTENT(IN) :: key
    !! key in the sub table
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: val
    !! value, allocated only if the key is found

#ifdef DEBUG_VER
    CHARACTER(*), PARAMETER :: myName = "ReadOptional()"
#endif

    REAL(DFP) :: areal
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
  END SUBROUTINE ReadOptional

END SUBROUTINE GeneralizedAlphaMethodImportFromToml

!----------------------------------------------------------------------------
!                                             CollocationMethodImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE CollocationMethodImportFromToml(obj, table, astr, origin, stat)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(INOUT) :: astr
  !! methodName, the name of the sub table
  INTEGER(I4B), INTENT(INOUT) :: origin, stat
  !! position and status of the toml reader

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "CollocationMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  REAL(DFP) :: beta, gamma, theta
  REAL(DFP), PARAMETER :: default_beta = math%one / 6.0_DFP, &
                          default_gamma = math%half, &
                          default_theta = 1.4_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  beta = default_beta
  gamma = default_gamma
  theta = default_theta

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="beta", VALUE=beta, &
                  default_value=default_beta, origin=origin, stat=stat)
    CALL GetValue(table=node, key="gamma", VALUE=gamma, &
                  default_value=default_gamma, origin=origin, stat=stat)
    CALL GetValue(table=node, key="theta", VALUE=theta, &
                  default_value=default_theta, origin=origin, stat=stat)
  END IF

  CALL obj%CollocationMethod(beta=beta, gamma=gamma, theta=theta)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE CollocationMethodImportFromToml

!----------------------------------------------------------------------------
!                                                 HouboltMethodImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE HouboltMethodImportFromToml(obj, table, astr, origin, stat)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the algorithm
  TYPE(String), INTENT(INOUT) :: astr
  !! methodName, the name of the sub table
  INTEGER(I4B), INTENT(INOUT) :: origin, stat
  !! position and status of the toml reader

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "HouboltMethodImportFromToml()"
#endif

  TYPE(toml_table), POINTER :: node
  REAL(DFP) :: gamma1
  REAL(DFP), PARAMETER :: default_gamma1 = 1.5_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=math%no, stat=stat)

  gamma1 = default_gamma1

  IF (ASSOCIATED(node)) THEN
    CALL GetValue(table=node, key="gamma1", VALUE=gamma1, &
                  default_value=default_gamma1, origin=origin, stat=stat)
  END IF

  CALL obj%HouboltMethod(gamma1=gamma1)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE HouboltMethodImportFromToml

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
CHARACTER(4) :: aname

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

CALL GetValue(table=table, key="methodName", VALUE=astr, &
              default_value="NEWM", origin=origin, stat=stat, &
              isFound=isFound)

#ifdef DEBUG_VER
CALL AssertError1(isFound, myName, &
                  'cannot find methodName in the toml table; it gives '// &
                  'the name of the method')
#endif

! the assignment cuts or pads the name to four characters
aname = astr%chars()
aname = UpperCase(aname)

SELECT CASE (aname)

CASE ("NEWM", "TRAP")
  CALL NewmarkBetaMethodImportFromToml(obj=obj, table=table, astr=astr, &
                                       origin=origin, stat=stat)

CASE ("HHTA")
  CALL HHTAlphaMethodImportFromToml(obj=obj, table=table, astr=astr, &
                                    origin=origin, stat=stat)

CASE ("GENA", "GENE")
  CALL GeneralizedAlphaMethodImportFromToml(obj=obj, table=table, &
                                            astr=astr, origin=origin, &
                                            stat=stat)

CASE ("COLL")
  CALL CollocationMethodImportFromToml(obj=obj, table=table, astr=astr, &
                                       origin=origin, stat=stat)

CASE ("HOUB")
  CALL HouboltMethodImportFromToml(obj=obj, table=table, astr=astr, &
                                   origin=origin, stat=stat)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown methodName "'// &
                    astr%chars()//'", it should be Newmark, '// &
                    'Trapezoidal, HHTAlpha, GeneralizedAlpha, '// &
                    'Collocation or Houbolt')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
#endif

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
