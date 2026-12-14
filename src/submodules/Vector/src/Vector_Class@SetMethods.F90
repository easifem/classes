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

SUBMODULE(Vector_Class) SetMethods
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: OPERATOR(.tDOF.)
USE DOF_Method, ONLY: DOF_Set => Set
USE GlobalData, ONLY: DOFToNodes
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NodesToDOF
USE GlobalData, ONLY: NONE
USE RealVector_Method, ONLY: RealVector_Set => Set

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Vector_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set1()"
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
  isok = nodenum .LE. obj%tSize
  CALL AssertError1(isok, myName, 'nodenum = '//ToString(nodenum)// &
                    ' is greater than tSize = '//ToString(obj%tSize))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, nodenum=[nodenum], VALUE=[VALUE])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set1

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set2()"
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
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set2

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set3()"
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
  isok = obj%tSize .EQ. SIZE(VALUE)
  CALL AssertError1(isok, myName, 'SIZE(VALUE) = '// &
                    ToString(SIZE(VALUE))//' should be tSize = '// &
                    ToString(obj%tSize))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set3

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set4()"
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
  isok = ALL(nodenum .LE. obj%tSize)
  CALL AssertError1(isok, myName, 'some nodenum are greater than '// &
                    'tSize = '//ToString(obj%tSize))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, nodenum=nodenum, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set4

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set5()"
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
  isok = (istart .LE. obj%tSize) .AND. (iend .LE. obj%tSize)
  CALL AssertError1(isok, myName, 'istart = '//ToString(istart)// &
                    ' or iend = '//ToString(iend)// &
                    ' is greater than tSize = '//ToString(obj%tSize))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, istart=istart, iend=iend, &
                    stride=stride, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set5

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set6()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: nrange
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
IF (isok) THEN
  nrange = (iend - istart + stride) / stride
  isok = SIZE(VALUE) .EQ. nrange
  CALL AssertError1(isok, myName, 'SIZE(VALUE) = '// &
                    ToString(SIZE(VALUE))//' should be '// &
                    ToString(nrange))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL RealVector_Set(obj%realVec, istart=istart, iend=iend, &
                    stride=stride, VALUE=VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set6

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_set7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_set7()"
LOGICAL(LGT) :: isok
#endif
REAL(DFP), ALLOCATABLE :: localValue(:)
INTEGER(I4B) :: ii, jj, kk

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'Vector object is not initiated')
IF (isok) THEN
  isok = (storageFMT .EQ. FMT_DOF) .OR. (storageFMT .EQ. FMT_NODES)
  CALL AssertError1(isok, myName, 'storageFMT should be either '// &
                    ToString(FMT_DOF)//' or '//ToString(FMT_NODES))
END IF
IF (isok) THEN
  IF (PRESENT(dofs)) THEN
    ii = SIZE(dofs) * SIZE(nodeNum)
  ELSE
    ii = (.tDOF.obj%dof) * SIZE(nodeNum)
  END IF
  isok = ii .EQ. SIZE(VALUE)
  CALL AssertError1(isok, myName, 'SIZE(VALUE) = '// &
                    ToString(SIZE(VALUE))//' should be '//ToString(ii))
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

IF (PRESENT(dofs)) THEN
  ALLOCATE (localValue(SIZE(nodeNum)))
  DO ii = 1, SIZE(dofs)
    IF (storageFMT .EQ. FMT_DOF) THEN
      DO jj = 1, SIZE(nodeNum)
        kk = (ii - 1) * SIZE(nodeNum) + jj
        localValue(jj) = VALUE(kk)
      END DO
    ELSE
      DO jj = 1, SIZE(nodeNum)
        kk = (jj - 1) * SIZE(dofs) + ii
        localValue(jj) = VALUE(kk)
      END DO
    END IF
    CALL DOF_Set(vec=obj%realVec%val, obj=obj%dof, nodenum=nodeNum, &
                 VALUE=localValue, idof=dofs(ii))
  END DO
ELSE
  IF (storageFMT .EQ. obj%dof%storageFMT) THEN
    CALL DOF_Set(vec=obj%realVec%val, obj=obj%dof, nodenum=nodeNum, &
             VALUE=VALUE, conversion=[NONE])
  ELSE IF (storageFMT .EQ. FMT_NODES) THEN
    CALL DOF_Set(vec=obj%realVec%val, obj=obj%dof, nodenum=nodeNum, &
             VALUE=VALUE, conversion=[NodesToDOF])
  ELSE
    CALL DOF_Set(vec=obj%realVec%val, obj=obj%dof, nodenum=nodeNum, &
             VALUE=VALUE, conversion=[DOFToNodes])
  END IF
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_set7

#include "../../include/errors.F90"

END SUBMODULE SetMethods
