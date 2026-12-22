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
! summary: Methods of MatrixField_ that get a column

SUBMODULE(MatrixField_Class) GetColMethods
USE CSRMatrix_Method, ONLY: GetColumn
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: GetIDOF
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixField_Class@GetColMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn1()"
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(VALUE)
IF (isok) THEN
  CALL GetColumn(obj=obj%mat, nodenum=globalNode, idof=idof, VALUE=VALUE, &
                 scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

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

CALL GetColumn(obj=obj%mat, nodenum=globalNode, idof=idof, &
               VALUE=obj%tempVec(1:ii), &
               scale=scale, addContribution=addContribution)

CALL nodeFieldVal%SetMultiple(VALUE=obj%tempVec(1:ii), istart=1, iend=ii, &
                              stride=1)

#ifdef DEBUG_VER
obj%isTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn1

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn2()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ii = GetIDOF(obj=obj%mat%csr%idof, ivar=ivar, idof=idof)

CALL obj%GetColumn(globalNode=globalNode, islocal=islocal, &
                   idof=ii, VALUE=VALUE, nodefieldVal=nodefieldVal, &
                   scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn2

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn3()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ii = GetIDOF(obj=obj%mat%csr%idof, ivar=ivar, spaceCompo=spaceCompo, &
             timeCompo=timeCompo)

CALL obj%GetColumn(globalNode=globalNode, islocal=islocal, &
                   idof=ii, VALUE=VALUE, nodefieldVal=nodefieldVal, &
                   scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn3

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn4()"
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(VALUE)
IF (isok) THEN
  CALL GetColumn(obj=obj%mat, nodenum=globalNode, &
                 ivar=ivar, spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=VALUE, scale=scale, addContribution=addContribution)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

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

CALL GetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
               spaceCompo=spaceCompo, timeCompo=timeCompo, &
               VALUE=obj%tempVec(1:ii), &
               scale=scale, addContribution=addContribution)

CALL nodeFieldVal%SetMultiple(VALUE=obj%tempVec(1:ii), istart=1, iend=ii, &
                              stride=1)

#ifdef DEBUG_VER
obj%isTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn4

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn5()"
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(VALUE)
IF (isok) THEN
  CALL GetColumn(obj=obj%mat, nodenum=globalNode, &
                 ivar=ivar, spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=VALUE, scale=scale, addContribution=addContribution)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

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

CALL GetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
               spaceCompo=spaceCompo, timeCompo=timeCompo, &
               VALUE=obj%tempVec(1:ii), &
               scale=scale, addContribution=addContribution)

CALL nodeFieldVal%SetMultiple(VALUE=obj%tempVec(1:ii), istart=1, iend=ii, &
                              stride=1)

#ifdef DEBUG_VER
obj%isTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn5

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn6()"
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(VALUE)
IF (isok) THEN
  CALL GetColumn(obj=obj%mat, nodenum=globalNode, &
                 ivar=ivar, spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=VALUE, scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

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

CALL GetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
               spaceCompo=spaceCompo, timeCompo=timeCompo, &
               VALUE=obj%tempVec(1:ii), &
               scale=scale, addContribution=addContribution)

CALL nodeFieldVal%SetMultiple(VALUE=obj%tempVec(1:ii), istart=1, iend=ii, &
                              stride=1)

#ifdef DEBUG_VER
obj%isTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn6

!----------------------------------------------------------------------------
!                                                                 GetColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColumn7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetColumn7()"
#endif
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

isok = PRESENT(VALUE)

IF (isok) THEN
  CALL GetColumn(obj=obj%mat, nodenum=globalNode, &
                 ivar=ivar, spaceCompo=spaceCompo, timeCompo=timeCompo, &
                 VALUE=VALUE, scale=scale, addContribution=addContribution)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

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

CALL GetColumn(obj=obj%mat, nodenum=globalNode, ivar=ivar, &
               spaceCompo=spaceCompo, timeCompo=timeCompo, &
               VALUE=obj%tempVec(1:ii), &
               scale=scale, addContribution=addContribution)

CALL nodeFieldVal%SetMultiple(VALUE=obj%tempVec(1:ii), istart=1, iend=ii, &
                              stride=1)

#ifdef DEBUG_VER
obj%isTempVecInUse = .FALSE.
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetColumn7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetColMethods
