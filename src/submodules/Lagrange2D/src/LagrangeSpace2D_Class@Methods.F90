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

SUBMODULE(LagrangeSpace2D_Class) Methods
USE AbstractPolynomialSpace2D_Class, ONLY: AbstractPolynomialSpace2DDeallocate
USE AbstractPolynomialSpace2D_Class, ONLY: AbstractPolynomialSpace2DDisplay
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GE_LUMethods, ONLY: GetLU
USE GE_LUMethods, ONLY: Inv
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Polynomial2D_Class, ONLY: Polynomial2D
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LagrangeSpace2D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

INTEGER(I4B) :: ii, n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractPolynomialSpace2DDeallocate(obj)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  DO ii = 1, n
    CALL obj%x(ii)%Deallocate()
  END DO
  DEALLOCATE (obj%x)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%Deallocate()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
INTEGER(I4B) :: ndof
#endif

INTEGER(I4B) :: ii, n, info
REAL(DFP), ALLOCATABLE :: V(:, :)
INTEGER(I4B), ALLOCATABLE :: ipiv(:), degree(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%Deallocate()
n = SIZE(x, 2)

#ifdef DEBUG_VER
ndof = LagrangeDOF(order=order, elemType=elemType)
CALL AssertError2(n, ndof, myName, &
                  "a=number of points in x, "// &
                  "b=LagrangeDOF(order, elemType)")
IF (n .NE. ndof) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ALLOCATE (V(n, n), ipiv(n), degree(n, 2))
ipiv = 0_I4B
degree = LagrangeDegree(order=order, elemType=elemType)
V = LagrangeVandermonde(order=order, xij=x, elemType=elemType)
CALL GetLU(A=V, IPIV=ipiv, info=info)
CALL Inv(A=V, IPIV=ipiv, info=info)
CALL obj%SetParam(n=order)
ALLOCATE (obj%x(n))
DO ii = 1, n
  obj%x(ii) = Polynomial2D(coeff=V(:, ii), degree=degree, &
                           varname1=varname1, varname2=varname2)
END DO

IF (ALLOCATED(V)) DEALLOCATE (V)
IF (ALLOCATED(ipiv)) DEALLOCATE (ipiv)
IF (ALLOCATED(degree)) DEALLOCATE (degree)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                            LagrangeSpace2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace2D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace2D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate(order=order, x=x, varname1=varname1, &
                  varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace2D1

!----------------------------------------------------------------------------
!                                                    LagrangeSpace2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace2D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace2D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate(order=order, x=x, varname1=varname1, &
                  varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace2D_Pointer1

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: n, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractPolynomialSpace2DDisplay(obj=obj, msg=msg, unitno=unitno)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  CALL Display(n, "Total Basis=", unitno=unitno)
  DO ii = 1, n
    CALL obj%x(ii)%Display(msg="N("//ToString(ii)//")=", unitno=unitno)
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                              GetTotalBasis
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalBasis
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalBasis()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0_I4B
IF (ALLOCATED(obj%x)) ans = SIZE(obj%x)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalBasis

!----------------------------------------------------------------------------
!                                                                   GetBasis
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBasis
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBasis()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (i .GE. 1_I4B) .AND. (i .LE. obj%GetTotalBasis())
CALL AssertError1(isok, myName, &
                  "i="//ToString(i)//" is out of bounds, total basis="// &
                  ToString(obj%GetTotalBasis()))
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = obj%x(i)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBasis

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
