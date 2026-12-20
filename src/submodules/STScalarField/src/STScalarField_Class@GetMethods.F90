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

SUBMODULE(STScalarField_Class) GetMethods
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: OPERATOR(.tnodes.)
USE FEVariable_Method, ONLY: NodalVariable
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE RealVector_Method, ONLY: GetValue_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "STScalarField_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get1()"
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: bool1, bool2
INTEGER(I4B) :: s(3), indx(obj%timeCompo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

bool1 = PRESENT(globalNode)
bool2 = PRESENT(timeCompo)

#ifdef DEBUG_VER

isok = .NOT. (bool1 .AND. bool2)

CALL AssertError1(isok, myName, &
                  "Both globalNode and timeCompo cannot be present")

isok = bool1 .OR. bool2
CALL AssertError1(isok, myName, &
                  "Either globalNode or timeCompo should be present")

IF (bool1) THEN
  isok = SIZE(VALUE) .GE. obj%timeCompo
  CALL AssertError1(isok, myName, "Size of value is not enough")
END IF

IF (bool2) THEN
  isok = SIZE(VALUE) .GE. (obj%dof .tNodes. 1_I4B)
  CALL AssertError1(isok, myName, "Size of value is not enough")
END IF

IF (PRESENT(islocal)) THEN
  CALL AssertError1(islocal, myName, &
                    "globalNode should be a local node, islocal = true")
END IF

#endif

! globalnode present
IF (bool1) THEN
  CALL GetNodeLoc_(obj=obj%dof, idof=obj%idofs, nodenum=globalNode, &
                   ans=indx, tsize=tsize)

  CALL obj%GetMultiple(indx=indx, VALUE=VALUE, tsize=tsize)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

!> Get all values of timeCompo
! IF (bool2) THEN

tsize = obj%dof .tNodes. 1_I4B

s = GetNodeLoc(obj=obj%dof, idof=timeCompo)

CALL obj%GetMultiple(istart=s(1), iend=s(2), stride=s(3), VALUE=VALUE, &
                     tsize=tsize)

! END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get1

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get2()"
#endif

INTEGER(I4B) :: s(3), jj, mynrow
INTEGER(I4B) :: indx(obj%timeCompo)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  "STScalarField_:: obj is not initiated")
#endif

#ifdef DEBUG_VER
IF (storageFMT .EQ. TypeFieldOpt%storageFormatDOF) THEN
  nrow = obj%dof .tNodes. 1
  ncol = obj%timeCompo

ELSE
  ncol = obj%dof .tNodes. 1
  nrow = obj%timeCompo
END IF

isok = SIZE(VALUE, 1) .GE. nrow
CALL AssertError1(isok, myName, "Number of rows in value is not enough")

isok = SIZE(VALUE, 2) .GE. ncol
CALL AssertError1(isok, myName, "Number of cols in not enough")
#endif

isok = obj%engine%INDEX("NATIVE") .EQ. math%one_i
IF (isok) THEN

  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, idof=obj%idofs, &
                 VALUE=VALUE, nrow=nrow, ncol=ncol, storageFMT=storageFMT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

IF (storageFMT .EQ. TypeFieldOpt%storageFormatDOF) THEN
  nrow = obj%dof .tNodes. 1
  ncol = obj%timeCompo

!$OMP PARALLEL DO PRIVATE(jj, mynrow, s)
  DO jj = 1, ncol
    s = GetNodeLoc(obj=obj%dof, idof=jj)

    CALL obj%GetMultiple(istart=s(1), iend=s(2), stride=s(3), &
                         VALUE=VALUE(:, jj), tsize=mynrow)

  END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

nrow = obj%timeCompo
ncol = obj%dof .tNodes. 1

!$OMP PARALLEL DO PRIVATE(jj, indx, mynrow)
DO jj = 1, ncol
  CALL GetNodeLoc_(obj=obj%dof, idof=obj%idofs, nodenum=jj, ans=indx, &
                   tsize=mynrow)
  CALL obj%GetMultiple(indx=indx, VALUE=VALUE(:, jj), tsize=mynrow)
END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get2

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get3()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: jj, mynrow

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "./include/localNodeError.F90"

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  "STScalarField_:: obj is not initiated")

IF (storageFMT .EQ. TypeFieldOpt%storageFormatDOF) THEN
  nrow = SIZE(globalNode)
  ncol = obj%timeCompo

ELSE
  ncol = SIZE(globalNode)
  nrow = obj%timeCompo
END IF

isok = SIZE(VALUE, 1) .GE. nrow
CALL AssertError1(isok, myName, "Number of rows in value is not enough")

isok = SIZE(VALUE, 2) .GE. ncol
CALL AssertError1(isok, myName, "Number of cols in not enough")
#endif

isok = obj%engine%INDEX("NATIVE") .EQ. math%one_i
IF (isok) THEN
  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, idof=obj%idofs, &
                 VALUE=VALUE, nrow=nrow, ncol=ncol, storageFMT=storageFMT, &
                 nodenum=globalNode)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

IF (storageFMT .EQ. TypeFieldOpt%storageFormatDOF) THEN
  nrow = SIZE(globalNode)
  ncol = obj%timeCompo

!$OMP PARALLEL DO PRIVATE(jj, mynrow)
  DO jj = 1, ncol
    CALL obj%Get(globalNode=globalNode, islocal=islocal, VALUE=VALUE(:, jj), &
                 tsize=mynrow, timeCompo=jj)
  END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

nrow = obj%timeCompo
ncol = SIZE(globalNode)

!$OMP PARALLEL DO PRIVATE(jj, mynrow)
DO jj = 1, ncol
  CALL obj%Get(globalNode=globalNode(jj), VALUE=VALUE(:, jj), &
               tsize=mynrow)
END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get3

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get4()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "./include/localNodeError.F90"

isok = obj%engine%INDEX("NATIVE") .EQ. math%one_i
IF (isok) THEN

  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, ivar=1, &
                 idof=timeCompo, VALUE=VALUE, tsize=tsize, &
                 nodenum=globalNode)

ELSE

  CALL me_if_not_native

END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

SUBROUTINE me_if_not_native
  INTEGER(I4B) :: indx(SIZE(globalNode))
  CALL GetNodeLoc_(obj=obj%dof, nodenum=globalNode, idof=timeCompo, &
                   ans=indx, tsize=tsize)
  CALL obj%GetMultiple(indx=indx, VALUE=VALUE, tsize=tsize)
END SUBROUTINE

END PROCEDURE obj_Get4

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get5()"
#endif

INTEGER(I4B) :: indx

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "./include/localNodeError.F90"

indx = GetNodeLoc(obj=obj%dof, nodenum=globalNode, idof=timeCompo)
CALL obj%GetSingle(indx=indx, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get5

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get6()"
#endif

REAL(DFP), ALLOCATABLE :: v(:, :)
INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! v(j, a): node globalNode(j), time component a (easifemBase layout)
nrow = SIZE(globalNode)
ncol = obj%timeCompo
ALLOCATE (v(nrow, ncol))

CALL obj%Get(VALUE=v, nrow=nrow, ncol=ncol, globalNode=globalNode, &
             islocal=islocal, storageFMT=TypeField%storageFormatDOF)

VALUE = NodalVariable(v, TypeFEVariableScalar, TypeFEVariableSpaceTime)

DEALLOCATE (v)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get6

!----------------------------------------------------------------------------
!                                                           GetFEVariable
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFEVariable
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFEVariable()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%Get(globalNode=globalNode, VALUE=VALUE, islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFEVariable

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
