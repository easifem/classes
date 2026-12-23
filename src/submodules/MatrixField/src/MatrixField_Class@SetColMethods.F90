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

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Methods of MatrixField_ that set a column

SUBMODULE(MatrixField_Class) SetColMethods
USE Basetype, ONLY: DOF_
USE CSRMatrix_Method, ONLY: GetDOFPointer
USE CSRMatrix_Method, ONLY: SetColumn
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: GetIDOF
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixField_Class@SetColMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn1()"
#endif
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(scalarVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, idof=idof, VALUE=scalarVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(vecVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, idof=idof, VALUE=vecVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(nodeFieldVal)
IF (isok) THEN
  ii = nodeFieldVal%SIZE()

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, ii, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL nodeFieldVal%GetMultiple(VALUE=obj%tempVec(1:ii), istart=1, &
                                iend=ii, stride=1, tsize=tsize)

  CALL SetColumn(obj=obj%mat, nodenum=globalNode, idof=idof, &
                 VALUE=obj%tempVec(1:ii))

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn1

!----------------------------------------------------------------------------
!                                                                 SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn2()"
#endif
INTEGER(I4B) :: indx
TYPE(DOF_), POINTER :: adof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

adof => GetDOFPointer(obj%mat, 1)
indx = GetIDOF(obj=adof, ivar=ivar, idof=idof)
CALL obj%SetColumn( &
  globalNode=globalNode, islocal=islocal, idof=indx, &
  scalarVal=scalarVal, vecVal=vecVal, nodeFieldVal=nodeFieldVal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn2

!----------------------------------------------------------------------------
!                                                                 SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn3()"
#endif
INTEGER(I4B) :: indx
TYPE(DOF_), POINTER :: adof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

adof => GetDOFPointer(obj%mat, 1)

indx = GetIDOF( &
       obj=adof, ivar=ivar, spaceCompo=spaceCompo, timeCompo=timeCompo)

CALL obj%SetColumn( &
  globalNode=globalNode, islocal=islocal, idof=indx, &
  scalarVal=scalarVal, vecVal=vecVal, nodeFieldVal=nodeFieldVal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn3

!----------------------------------------------------------------------------
!                                                                  SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn4()"
#endif
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(scalarVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=scalarVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(vecVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=vecVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(nodeFieldVal)
IF (isok) THEN
  ii = nodeFieldVal%SIZE()

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, ii, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL nodeFieldVal%GetMultiple(VALUE=obj%tempVec(1:ii), istart=1, &
                                iend=ii, stride=1, tsize=tsize)

  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=obj%tempVec(1:ii))

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn4

!----------------------------------------------------------------------------
!                                                                  SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn5()"
#endif
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(scalarVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=scalarVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(vecVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=vecVal)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(nodeFieldVal)
IF (isok) THEN
  ii = nodeFieldVal%SIZE()

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, ii, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL nodeFieldVal%GetMultiple(VALUE=obj%tempVec(1:ii), istart=1, &
                                iend=ii, stride=1, tsize=tsize)

  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=obj%tempVec(1:ii))

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn5

!----------------------------------------------------------------------------
!                                                                  SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn6()"
#endif
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(scalarVal)

IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=scalarVal)

  RETURN

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END IF

isok = PRESENT(vecVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=vecVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(nodeFieldVal)
IF (isok) THEN
  ii = nodeFieldVal%SIZE()

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, ii, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL nodeFieldVal%GetMultiple(VALUE=obj%tempVec(1:ii), istart=1, &
                                iend=ii, stride=1, tsize=tsize)

  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=obj%tempVec(1:ii))

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn6

!----------------------------------------------------------------------------
!                                                                  SetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetColumn7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetColumn7()"
#endif
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(scalarVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=scalarVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(vecVal)
IF (isok) THEN
  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, VALUE=vecVal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isok = PRESENT(nodeFieldVal)
IF (isok) THEN
  ii = nodeFieldVal%SIZE()

#ifdef DEBUG_VER
  isok = .NOT. obj%isTempVecInUse
  CALL AssertError1(isok, myName, "obj%tempVec is already in use")
  obj%isTempVecInUse = .TRUE.
#endif

  CALL Reallocate(obj%tempVec, ii, isExpand=math%yes, &
                  expandFactor=math%two_i)
  CALL nodeFieldVal%GetMultiple(VALUE=obj%tempVec(1:ii), istart=1, &
                                iend=ii, stride=1, tsize=tsize)

  CALL SetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
                 spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=obj%tempVec(1:ii))

#ifdef DEBUG_VER
  obj%isTempVecInUse = .FALSE.
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetColumn7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetColMethods
