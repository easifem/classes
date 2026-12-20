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

SUBMODULE(AbstractNodeField_Class) BlasMethods
USE BaseType, ONLY: TypeConvergenceOpt
USE Display_Method, ONLY: ToString
USE RealVector_Method, ONLY: Axpy
USE RealVector_Method, ONLY: Copy
USE RealVector_Method, ONLY: Norm1
USE RealVector_Method, ONLY: Norm2
USE RealVector_Method, ONLY: Normi
USE RealVector_Method, ONLY: DOT_PRODUCT
USE RealVector_Method, ONLY: PMUL
USE RealVector_Method, ONLY: SCAL
USE RealVector_Method, ONLY: Swap
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "AbstractNodeField_Class@BlasMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                      AXPY1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x%GetEngineName(), &
                  myName, "x uses another engine than obj, "// &
                  "use Set(VALUE=x) between engines")
#endif

CALL AXPY(X=x%realvec, Y=obj%realvec, A=scale)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY1

!----------------------------------------------------------------------------
!                                                                      AXPY2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x1%GetEngineName(), &
                  myName, "x1 uses another engine than obj, "// &
                  "use Set(VALUE=x1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x2%GetEngineName(), &
                  myName, "x2 uses another engine than obj, "// &
                  "use Set(VALUE=x2) between engines")
#endif

CALL AXPY(X=x1%realvec, Y=obj%realvec, A=a1)
CALL AXPY(X=x2%realvec, Y=obj%realvec, A=a2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY2

!----------------------------------------------------------------------------
!                                                                      AXPY3
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x1%GetEngineName(), &
                  myName, "x1 uses another engine than obj, "// &
                  "use Set(VALUE=x1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x2%GetEngineName(), &
                  myName, "x2 uses another engine than obj, "// &
                  "use Set(VALUE=x2) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x3%GetEngineName(), &
                  myName, "x3 uses another engine than obj, "// &
                  "use Set(VALUE=x3) between engines")
#endif

CALL AXPY(x=x1%realvec, y=obj%realvec, a=a1)
CALL AXPY(x=x2%realvec, y=obj%realvec, a=a2)
CALL AXPY(x=x3%realvec, y=obj%realvec, a=a3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY3

!----------------------------------------------------------------------------
!                                                                       SCAL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SCAL
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SCAL()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL SCAL(x=obj%realvec, a=scale)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_SCAL

!----------------------------------------------------------------------------
!                                                                       COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_COPY
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_COPY()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
#endif

CALL COPY(y=obj%realvec, x=obj2%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_COPY

!----------------------------------------------------------------------------
!                                                                       Swap
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Swap
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Swap()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
#endif

#ifdef DEBUG_VER
CALL AssertError2(obj%SIZE(), obj2%SIZE(), myName, &
                  'obj%Size() and obj2%Size() are not same')
#endif

CALL Swap(x=obj%realvec, y=obj2%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Swap

!----------------------------------------------------------------------------
!                                                                      NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Norm2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0.0_DFP
ans = NORM2(obj=obj%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Norm2

!----------------------------------------------------------------------------
!                                                                       NORM1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Norm1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0.0
ans = NORM1(obj=obj%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Norm1

!----------------------------------------------------------------------------
!                                                                      NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Normi
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Normi()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0.0_DFP
ans = NORMi(obj=obj%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Normi

!----------------------------------------------------------------------------
!                                                                       Norm
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Norm()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (normType)
CASE (TypeConvergenceOpt%normL1)
  ans = obj%Norm1()
CASE (TypeConvergenceOpt%normL2)
  ans = obj%NORM2()
CASE (TypeConvergenceOpt%normInfinity)
  ans = obj%Normi()
CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "No case found for normType="//ToString(normType))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Norm

!----------------------------------------------------------------------------
!                                                                DOT_PRODUCT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DOT_PRODUCT
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_DOT_PRODUCT()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
#endif

ans = 0.0_DFP
ans = DOT_PRODUCT(obj1=obj%realvec, obj2=obj2%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                       PMUL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PMUL
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_PMUL()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj1%GetEngineName(), &
                  myName, "obj1 uses another engine than obj, "// &
                  "use Set(VALUE=obj1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
#endif

CALL PMUL(obj=obj%realvec, obj1=obj1%realvec, obj2=obj2%realvec)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_PMUL

!----------------------------------------------------------------------------
!                                                                 Reciprocal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Reciprocal
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Reciprocal()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! base Reciprocal needs two different vectors, so compute in place here
obj%realVec%val(:) = math%one / obj%realVec%val(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Reciprocal

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE BlasMethods
