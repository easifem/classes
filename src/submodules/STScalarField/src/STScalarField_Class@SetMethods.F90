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

SUBMODULE(STScalarField_Class) SetMethods
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: GetIndex_
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE ElemShapeData_Method, ONLY: ElemShapeDataDeallocate => DEALLOCATE
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE GlobalData, ONLY: SpaceTime
USE QuadraturePoint_Method, ONLY: QuadraturePointDeallocate => DEALLOCATE
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "STScalarField_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set1()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: myint1, myint2
#endif

INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, "STScalarField_::obj not initiated")
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  "Not callable for constant STScalar field")
#endif

#ifdef DEBUG_VER
myint1 = SIZE(VALUE)
myint2 = obj%timeCompo
CALL AssertError2(myint1, myint2, myName, &
                  "a=SIZE(VALUE), b=obj%timeCompo")
#endif

#include "../../include/localNodeError.F90"

#ifdef DEBUG_VER
isok = .NOT. obj%isIntTempVecInUse
CALL AssertError1(isok, myName, "obj%intTempVec is already in use")
obj%isIntTempVecInUse = .TRUE.
#endif

tsize = obj%timeCompo
CALL Reallocate(obj%intTempVec, tsize, isExpand=math%yes, &
                expandFactor=math%two_i)

CALL GetIndex_(obj=obj%dof, nodenum=globalNode, ans=obj%intTempVec, &
               tsize=tsize)

CALL obj%SetMultiple(indx=obj%intTempVec(1:tsize), VALUE=VALUE, &
                     scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
obj%isIntTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set1

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set2()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: idof, s(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')
#endif

#ifdef DEBUG_VER
CALL AssertError2(SIZE(VALUE), obj%timeCompo, myName, &
                  "a=SIZE(VALUE), b=obj%timeCompo")
#endif

DO idof = 1, obj%timeCompo
  s = GetNodeLoc(obj=obj%dof, idof=idof)
  CALL obj%SetMultiple(VALUE=VALUE(idof), istart=s(1), iend=s(2), &
                       stride=s(3), scale=scale, &
                       addContribution=addContribution)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set2

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set3()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, &
                  'timeCompo should be in [1, obj%timeCompo]')
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant field')
#endif

s = GetNodeLoc(obj=obj%dof, idof=timeCompo)
CALL obj%SetMultiple(VALUE=VALUE, istart=s(1), iend=s(2), stride=s(3), &
                     scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set3

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set4()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: nrow, myint1, myint2
#endif

INTEGER(I4B) :: jj, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')
#endif

#ifdef DEBUG_VER
IF (storageFMT .EQ. TypeFieldOpt%storageFormatNodes) THEN
  nrow = obj%timeCompo
  ncol = obj%dof .tNodes. 1
ELSE
  nrow = obj%dof .tNodes. 1
  ncol = obj%timeCompo
END IF

myint1 = SIZE(VALUE, 1)
myint2 = SIZE(VALUE, 2)

CALL AssertError2(myint1, nrow, myName, 'a=SIZE(VALUE, 1), b=nrow')
CALL AssertError2(myint2, ncol, myName, 'a=SIZE(VALUE, 2), b=ncol')
#endif

IF (storageFMT .EQ. TypeFieldOpt%storageFormatDOF) THEN
  DO jj = 1, obj%timeCompo
    CALL obj%Set(VALUE=VALUE(:, jj), timeCompo=jj, scale=scale, &
                 addContribution=addContribution)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

ncol = obj%dof .tNodes. 1
DO jj = 1, ncol
  CALL obj%Set(VALUE=VALUE(:, jj), scale=scale, &
               addContribution=addContribution, &
               globalNode=jj, islocal=math%yes)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set4

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set5()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  'STScalarField_::obj is not initiated')

isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, "timeCompo out of bound")

isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, "Not callable for constant field")

tsize = obj%dof .tNodes. timeCompo
CALL AssertError2(SIZE(VALUE), tsize, myName, &
                  "a=SIZE(VALUE), b=obj%dof.tNodes.timeCompo")
#endif

s = GetNodeLoc(obj=obj%dof, idof=timeCompo)
CALL obj%SetMultiple(VALUE=VALUE, scale=scale, istart=s(1), &
                     iend=s(2), stride=s(3), addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set5

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set6()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(3), vs(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::obj is not initiated')

isok = VALUE%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::value is not initiated')

isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')

isok = (objTimeCompo .GE. 1) .AND. (objTimeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, &
                  'objTimeCompo should be in [1, obj%timeCompo]')

isok = (valueTimeCompo .GE. 1) .AND. &
       (valueTimeCompo .LE. VALUE%timeCompo)
CALL AssertError1(isok, myName, &
                  'valueTimeCompo should be in [1, value%timeCompo]')
#endif

s = GetNodeLoc(obj=obj%dof, idof=objTimeCompo)
vs = GetNodeLoc(obj=VALUE%dof, idof=valueTimeCompo)

#ifdef DEBUG_VER
CALL AssertError2((s(2) - s(1)) / s(3) + 1, (vs(2) - vs(1)) / vs(3) + 1, &
                  myName, 'a=size of obj time component, '// &
                  'b=size of value time component')
#endif

! the engines of obj and VALUE copy the values, see SetMultiple5
CALL obj%SetMultiple( &
  istart=s(1), iend=s(2), stride=s(3), VALUE=VALUE, istart_value=vs(1), &
  iend_value=vs(2), stride_value=vs(3), scale=scale, &
  addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set6

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set7()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

DO ii = 1, SIZE(globalNode)
  CALL obj%Set(VALUE=VALUE, globalNode=globalNode(ii), &
               islocal=islocal, scale=scale, addContribution=addContribution)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set7

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set8()"
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  'STSCalarField_::obj is not initiated')

isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')

IF (storageFMT .EQ. NODES_FMT) THEN
  nrow = obj%timeCompo
  ncol = SIZE(globalNode)
ELSE
  nrow = SIZE(globalNode)
  ncol = obj%timeCompo
END IF

CALL AssertError2(SIZE(VALUE, 1), nrow, myName, &
                  'a=SIZE(VALUE, 1), b=nrow')

CALL AssertError2(SIZE(VALUE, 2), ncol, myName, &
                  'a=SIZE(VALUE, 2), b=ncol')
#endif

IF (storageFMT .EQ. NODES_FMT) THEN
  DO ii = 1, SIZE(globalNode)
    CALL obj%Set(VALUE=VALUE(:, ii), globalNode=globalNode(ii), &
                 scale=scale, addContribution=addContribution, &
                 islocal=islocal)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

DO ii = 1, obj%timeCompo
  CALL obj%Set(VALUE=VALUE(:, ii), globalNode=globalNode, &
               scale=scale, addContribution=addContribution, &
               islocal=islocal, timeCompo=ii)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set8

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set9
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set9()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  "STScalarField_::obj not initiated")
#endif

#ifdef DEBUG_VER
isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, "timeCompo is out of bound")
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')
#endif

#ifdef DEBUG_VER
CALL AssertError2(SIZE(VALUE), SIZE(globalNode), &
                  myName, 'a=SIZE(VALUE), b=size(globalNode)')
#endif

#include "../../include/localNodeError.F90"

#ifdef DEBUG_VER
isok = .NOT. obj%isIntTempVecInUse
CALL AssertError1(isok, myName, "obj%intTempVec is already in use")
obj%isIntTempVecInUse = .TRUE.
#endif

tsize = SIZE(globalNode)
CALL Reallocate(obj%intTempVec, tsize, isExpand=math%yes, &
                expandFactor=math%two_i)

CALL GetNodeLoc_(obj=obj%dof, idof=timeCompo, nodenum=globalNode, &
                 ans=obj%intTempVec, tsize=tsize)

CALL obj%SetMultiple(indx=obj%intTempVec(1:tsize), VALUE=VALUE, &
                     scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
obj%isIntTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set9

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set10
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set10()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: indx

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, "timeCompo is out of bound")
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, 'Not callable for constant STScalar field')
#endif

#include "../../include/localNodeError.F90"

indx = GetNodeLoc(obj=obj%dof, idof=timeCompo, nodenum=globalNode)

CALL obj%SetSingle(indx=indx, VALUE=VALUE, scale=scale, &
                   addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set10

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set11
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
CHARACTER(*), PARAMETER :: myName = "obj_Set11()"
#endif
INTEGER(I4B) :: ii, nsize, offset

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')
#endif

#include "../../include/localNodeError.F90"

SELECT CASE (VALUE%vartype)

CASE (SpaceTime)

#ifdef DEBUG_VER
  CALL AssertError2(VALUE%s(1), SIZE(globalNode), myName, &
                    "a=VALUE%s(1), b=SIZE(globalNode)")
  CALL AssertError2(VALUE%s(2), obj%timeCompo, myName, &
                    "a=VALUE%s(2), b=obj%timeCompo")
#endif

  ! VALUE%val is in (J, a) format (node, time component), so the a-th
  ! block of SIZE(globalNode) values is the a-th time component. Each
  ! block is set in place (obj_Set9), no copy is made.
  nsize = SIZE(globalNode)
  DO ii = 1, obj%timeCompo
    offset = (ii - 1) * nsize
    CALL obj%Set(VALUE=VALUE%val(offset + 1:offset + nsize), &
                 globalNode=globalNode, scale=scale, &
                 addContribution=addContribution, islocal=islocal, &
                 timeCompo=ii)
  END DO

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "No case found for value%varType="// &
                    ToString(VALUE%varType))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set11

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set12
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set12()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%SetAll(VALUE=VALUE, scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set12

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set13
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set13()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  "STScalarField_::obj is not initiated")
#endif

CALL obj%Set(VALUE=VALUE, scale=math%one, addContribution=math%no)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set13

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set14
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set14()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isNative
REAL(DFP), POINTER :: realvec(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  "STScalarField_::obj is not initiated")
#endif

#ifdef DEBUG_VER
isok = VALUE%IsInitiated()
CALL AssertError1(isok, myName, &
                  "STScalarField_::value is not initiated")
#endif

#ifdef DEBUG_VER
CALL AssertError2(VALUE%SIZE(), obj%SIZE(), myName, &
                  "a=VALUE%SIZE(), b=obj%SIZE()")
#endif

! Native engines store the values in realVec, other engines (LIS) do
! not: their values are first read into obj%tempVec.
isNative = INDEX(VALUE%GetEngineName(), "NATIVE") .EQ. 1
tsize = VALUE%SIZE()

IF (isNative) THEN
  realvec => VALUE%GetPointer()
  CALL obj%SetMultiple(istart=1_I4B, iend=tsize, stride=1_I4B, &
                       VALUE=realvec, scale=scale, &
                       addContribution=addContribution)
  realvec => NULL()
ELSE

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, tsize, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL VALUE%GetMultiple(istart=1_I4B, iend=tsize, stride=1_I4B, &
                         VALUE=obj%tempVec, tsize=ii)
  tsize = ii
  CALL obj%SetMultiple(istart=1_I4B, iend=tsize, stride=1_I4B, &
                       VALUE=obj%tempVec(1:tsize), scale=scale, &
                       addContribution=addContribution)

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set14

!----------------------------------------------------------------------------
!                                                         SetFromScalarField
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFromScalarField
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetFromScalarField()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = VALUE%IsInitiated()
CALL AssertError1(isok, myName, &
                  'ScalarField_::value is not initiated')
#endif

#ifdef DEBUG_VER
isok = obj%fieldType .NE. TypeField%constant
CALL AssertError1(isok, myName, &
                  'Not callable for constant STScalar field')

isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, "timeCompo out of bound")
#endif

s = GetNodeLoc(obj=obj%dof, idof=timeCompo)

! the engines of obj and VALUE copy the values, see SetMultiple5
CALL obj%SetMultiple( &
  istart=s(1), iend=s(2), stride=s(3), VALUE=VALUE, istart_value=1, &
  iend_value=VALUE%SIZE(), stride_value=1, scale=scale, &
  addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetFromScalarField

!----------------------------------------------------------------------------
!                                                           SetToScalarField
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetToScalarField
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetToScalarField()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(3), p(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, &
                  'STScalarField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
isok = VALUE%IsInitiated()
CALL AssertError1(isok, myName, &
                  'ScalarField_::value is not initiated')
#endif

#ifdef DEBUG_VER
isok = (timeCompo .GE. 1) .AND. (timeCompo .LE. obj%timeCompo)
CALL AssertError1(isok, myName, "timeCompo out of bound")
#endif

s = GetNodeLoc(obj=VALUE%dof, idof=math%one_i)
p = GetNodeLoc(obj=obj%dof, idof=timeCompo)

! VALUE must hold one time component of obj (same space FEDOF)
#ifdef DEBUG_VER
CALL AssertError2(VALUE%SIZE(), (p(2) - p(1)) / p(3) + 1, myName, &
                  "a=VALUE%SIZE(), b=size of one time component of obj")
#endif

! the engines of VALUE and obj copy the values, see SetMultiple5
CALL VALUE%SetMultiple( &
  istart=s(1), iend=s(2), stride=s(3), VALUE=obj, istart_value=p(1), &
  iend_value=p(2), stride_value=p(3), scale=scale, &
  addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetToScalarField

!----------------------------------------------------------------------------
!                                                               SetByFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetByFunction
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetByFunction()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: MAX_TOPO_SIZE = 8
CLASS(AbstractMesh_), POINTER :: meshptr
CLASS(AbstractFE_), POINTER :: feptr, geofeptr
INTEGER(I4B) :: telements, iel, maxNNS, maxGeoNNS, maxNips, tans, &
                xij_i, xij_j, tcon, ii, itime, ttime
LOGICAL(LGT) :: isTimeFEDOF
TYPE(QuadraturePoint_) :: cellQuad
TYPE(QuadraturePoint_) :: quad(MAX_TOPO_SIZE), facetQuad(MAX_TOPO_SIZE)
TYPE(ElemShapeData_) :: cellElemsd, geoCellElemsd
TYPE(ElemShapeData_) :: geoElemsd(MAX_TOPO_SIZE), &
                        geoFacetElemsd(MAX_TOPO_SIZE), &
                        elemsd(MAX_TOPO_SIZE), &
                        facetElemsd(MAX_TOPO_SIZE)
REAL(DFP), ALLOCATABLE :: xij(:, :), ans(:), massMat(:, :), &
                          funcValue(:), temp(:), sampleTimes(:), &
                          weights(:, :), samples(:, :)
INTEGER(I4B), ALLOCATABLE :: ipiv(:), con(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

meshptr => obj%fedof%GetMeshPointer()

#ifdef DEBUG_VER
isok = ASSOCIATED(meshptr)
CALL AssertError1(isok, myName, "meshptr is not associated.")
#endif

! f is evaluated at sampleTimes; the weights turn the values into the time
! DOFs. Without a timefedof the time DOFs are values of f.
isTimeFEDOF = ASSOCIATED(obj%timefedof)
IF (isTimeFEDOF) isTimeFEDOF = obj%timefedof%IsInitiated()

IF (isTimeFEDOF) THEN
  CALL obj%timefedof%GetTimeWeights(sampleTimes=sampleTimes, &
                                    weights=weights, times=times)
ELSE IF (PRESENT(times)) THEN
#ifdef DEBUG_VER
  isok = SIZE(times) .EQ. obj%timeCompo
  CALL AssertError1(isok, myName, &
                    'size of times should be obj%timeCompo='// &
                    ToString(obj%timeCompo))
#endif
  CALL Reallocate(sampleTimes, obj%timeCompo)
  CALL Reallocate(weights, obj%timeCompo, obj%timeCompo)
  sampleTimes = times(1:obj%timeCompo)
  weights = math%zero
  DO ii = 1, obj%timeCompo
    weights(ii, ii) = math%one
  END DO
ELSE
  CALL Reallocate(sampleTimes, 1)
  CALL Reallocate(weights, obj%timeCompo, 1)
  sampleTimes = math%zero
  weights = math%one
END IF
ttime = SIZE(sampleTimes)

maxNNS = obj%fedof%GetMaxTotalConnectivity()
maxGeoNNS = obj%geofedof%GetMaxTotalConnectivity()
maxNips = obj%fedof%GetMaxTotalQuadraturePoints()

CALL Reallocate(massMat, maxNNS, maxNNS)
CALL Reallocate(ipiv, maxNNS)
CALL Reallocate(xij, 3, maxGeoNNS)
CALL Reallocate(ans, maxNNS)
CALL Reallocate(temp, maxNNS)
CALL Reallocate(con, maxNNS)
CALL Reallocate(funcValue, maxNips)
CALL Reallocate(samples, maxNNS, ttime)

telements = meshptr%GetTotalElements()

DO iel = 1, telements
  IF (.NOT. meshptr%isElementActive(globalElement=iel, &
                                    islocal=math%yes)) CYCLE

  CALL obj%fedof%SetFE(globalElement=iel, islocal=math%yes)
  feptr => obj%fedof%GetFEPointer(globalElement=iel, islocal=math%yes)

  CALL obj%geofedof%SetFE(globalElement=iel, islocal=math%yes)
  geofeptr => obj%geofedof%GetFEPointer(globalElement=iel, &
                                        islocal=math%yes)

  CALL meshptr%GetNodeCoord(nodeCoord=xij, nrow=xij_i, ncol=xij_j, &
                            globalElement=iel, islocal=math%yes)

  CALL obj%fedof%GetConnectivity_(ans=con, tsize=tcon, opt="A", &
                                  globalElement=iel, islocal=math%yes)

  DO itime = 1, ttime
    CALL feptr%GetDOFValue(geofeptr=geofeptr, elemsd=elemsd, &
                           geoElemsd=geoElemsd, facetElemsd=facetElemsd, &
                           geoFacetElemsd=geoFacetElemsd, &
                           cellElemsd=cellElemsd, &
                           geoCellElemsd=geoCellElemsd, quad=quad, &
                           facetQuad=facetQuad, cellQuad=cellQuad, &
                           xij=xij, times=sampleTimes(itime), func=func, &
                           ans=ans, tsize=tans, massMat=massMat, &
                           ipiv=ipiv, funcValue=funcValue, temp=temp)
    samples(1:tans, itime) = ans(1:tans)
  END DO

  DO itime = 1, obj%timeCompo
    ans(1:tans) = MATMUL(samples(1:tans, 1:ttime), weights(itime, 1:ttime))
    CALL obj%Set(VALUE=ans(1:tans), globalNode=con(1:tcon), &
                 islocal=math%yes, timeCompo=itime)
  END DO
END DO

DEALLOCATE (massMat, ipiv, xij, ans, temp, con, funcValue, &
            sampleTimes, weights, samples)

DO ii = 1, MAX_TOPO_SIZE
  CALL QuadraturePointDeallocate(quad(ii))
  CALL QuadraturePointDeallocate(facetQuad(ii))
  CALL ElemShapeDataDeallocate(elemsd(ii))
  CALL ElemShapeDataDeallocate(facetElemsd(ii))
  CALL ElemShapeDataDeallocate(geoElemsd(ii))
  CALL ElemShapeDataDeallocate(geoFacetElemsd(ii))
END DO

CALL QuadraturePointDeallocate(cellQuad)
CALL ElemShapeDataDeallocate(cellElemsd)
CALL ElemShapeDataDeallocate(geoCellElemsd)

NULLIFY (meshptr, feptr, geofeptr)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetByFunction

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
