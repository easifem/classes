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
! summary: Get methods of MatrixField_

SUBMODULE(MatrixField_Class) GetMethods
USE CSRMatrix_Method, ONLY: CSRMatrix_Size => Size
USE CSRMatrix_Method, ONLY: CSRMatrix_Shape => Shape
USE CSRMatrix_Method, ONLY: GetValue
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: OPERATOR(.Names.)
USE DOF_Method, ONLY: OPERATOR(.spacecomponents.)
USE DOF_Method, ONLY: OPERATOR(.timecomponents.)
USE DOF_Method, ONLY: OPERATOR(.tNames.)
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixField_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                        GetTotalPhysicalVars
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPhysicalVars
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalPhysicalVars()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! physical variables of the rows
ans = .tNames. obj%mat%csr%idof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalPhysicalVars

!----------------------------------------------------------------------------
!                                                            GetPhysicalNames
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPhysicalNames
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPhysicalNames()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: aint
#endif
CHARACTER(1), ALLOCATABLE :: names(:)
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! names of the physical variables of the rows
names = .Names. obj%mat%csr%idof

#ifdef DEBUG_VER
aint = SIZE(ans)
isok = SIZE(names) .EQ. aint
CALL AssertError1(isok, myName, &
                  'The size of ans ('//ToString(aint)// &
                  ') is not same as total physical variables = '// &
                  ToString(SIZE(names)))
#endif

DO ii = 1, SIZE(names)
  ans(ii) = names(ii)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPhysicalNames

!----------------------------------------------------------------------------
!                                                            GetSpaceCompo
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSpaceCompo
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSpaceCompo()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = tPhysicalVars .EQ. (.tNames. obj%mat%csr%idof)
CALL AssertError1(isok, myName, &
                  'tPhysicalVars is not same as total physical variables')
#endif

! space components of the physical variables of the rows
ans = .spacecomponents. obj%mat%csr%idof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSpaceCompo

!----------------------------------------------------------------------------
!                                                            GetTimeCompo
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTimeCompo
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTimeCompo()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = tPhysicalVars .EQ. (.tNames. obj%mat%csr%idof)
CALL AssertError1(isok, myName, &
                  'tPhysicalVars is not same as total physical variables')
#endif

! time components of the physical variables of the rows
ans = .timecomponents. obj%mat%csr%idof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTimeCompo

!----------------------------------------------------------------------------
!                                                               GetStorageFMT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetStorageFMT
ans = MYSTORAGEFORMAT
END PROCEDURE obj_GetStorageFMT

!----------------------------------------------------------------------------
!                                                           IsSubmatInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsSubmatInitiated
ans = obj%isSubmatInit
END PROCEDURE obj_IsSubmatInitiated

!----------------------------------------------------------------------------
!                                                                       SIZE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Size
ans = CSRMatrix_SIZE(obj%mat, dim)
END PROCEDURE obj_Size

!----------------------------------------------------------------------------
!                                                                      SHAPE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Shape
ans = CSRMatrix_SHAPE(obj%mat)
END PROCEDURE obj_Shape

!----------------------------------------------------------------------------
!                                                                      Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, nodenum=globalNode, &
              storageFMT=storageFMT, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get1

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get2
#ifdef DEBUG_VER

CHARACTER(*), PARAMETER :: myName = "obj_Get2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, idof=idof, jdof=jdof, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Get2

!----------------------------------------------------------------------------
!                                                                      Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get3
#ifdef DEBUG_VER

CHARACTER(*), PARAMETER :: myName = "obj_Get3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, ivar=ivar, jvar=jvar, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Get3

!----------------------------------------------------------------------------
!                                                                      Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get4()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, ivar=ivar, jvar=jvar, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum, idof=idof, jdof=jdof, &
              nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get4

!----------------------------------------------------------------------------
!                                                                      Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get5()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, ivar=ivar, jvar=jvar, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum, idof=idof, jdof=jdof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Get5

!----------------------------------------------------------------------------
!                                                                      Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get6()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, ivar=ivar, jvar=jvar, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum, ispacecompo=ispacecompo, &
              jspacecompo=jspacecompo, itimecompo=itimecompo, &
              jtimecompo=jtimecompo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Get6

!----------------------------------------------------------------------------
!                                                                     Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get7()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

CALL GetValue(obj=obj%mat, VALUE=VALUE, ivar=ivar, jvar=jvar, &
              iNodeNum=iNodeNum, jNodeNum=jNodeNum, ispacecompo=ispacecompo, &
              jspacecompo=jspacecompo, itimecompo=itimecompo, &
              jtimecompo=jtimecompo, &
              nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Get7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
