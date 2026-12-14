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

SUBMODULE(Vector_Class) GetMethods
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: LGT
USE RealVector_Method, ONLY: Get

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Vector_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   get
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_get1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_get1()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'Vector object is not initiated')
IF (isok) THEN
  isok = (nodenum .GE. 1) .AND. (nodenum .LE. obj%tSize)
  CALL AssertError1(isok, myName, 'nodenum = '//ToString(nodenum)// &
                    ' is out of bound [1, '//ToString(obj%tSize)//']')
END IF
IF (.NOT. isok) THEN
  ans = 0.0_DFP
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = Get(obj=obj%realVec, nodenum=nodenum, dataType=1.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_get1

!----------------------------------------------------------------------------
!                                                                   get
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_get2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_get2()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'Vector object is not initiated')
IF (.NOT. isok) THEN
  ALLOCATE (ans(0))
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = Get(obj=obj%realVec, dataType=1.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_get2

!----------------------------------------------------------------------------
!                                                                   get
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_get3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_get3()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'Vector object is not initiated')
IF (isok) THEN
  isok = ALL(nodenum .GE. 1) .AND. ALL(nodenum .LE. obj%tSize)
  CALL AssertError1(isok, myName, 'some nodenum are out of bound [1, '// &
                    ToString(obj%tSize)//']')
END IF
IF (.NOT. isok) THEN
  ans = 0.0_DFP
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = Get(obj=obj%realVec, nodenum=nodenum, dataType=1.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_get3

!----------------------------------------------------------------------------
!                                                                   get
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_get4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_get4()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'Vector object is not initiated')
IF (isok) THEN
  isok = (istart .GE. 1) .AND. (istart .LE. obj%tSize) &
         .AND. (iend .GE. 1) .AND. (iend .LE. obj%tSize)
  CALL AssertError1(isok, myName, 'istart = '//ToString(istart)// &
                    ' or iend = '//ToString(iend)// &
                    ' is out of bound [1, '//ToString(obj%tSize)//']')
END IF
IF (.NOT. isok) THEN
  ALLOCATE (ans(0))
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = Get(obj=obj%realVec, istart=istart, iend=iend, stride=stride, &
          dataType=1.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_get4

#include "../../include/errors.F90"

END SUBMODULE GetMethods
