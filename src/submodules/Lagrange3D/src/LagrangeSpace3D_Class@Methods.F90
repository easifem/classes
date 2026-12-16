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

SUBMODULE(LagrangeSpace3D_Class) Methods
USE AbstractPolynomialSpace3D_Class, ONLY: &
  AbstractPolynomialSpace3DDeallocate
USE AbstractPolynomialSpace3D_Class, ONLY: &
  AbstractPolynomialSpace3DDisplay
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE GE_LUMethods, ONLY: GetLU
USE GE_LUMethods, ONLY: Inv
#ifdef DEBUG_VER
USE GlobalData, ONLY: LGT
#endif
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Polynomial3D_Class, ONLY: Polynomial3D
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LagrangeSpace3D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
INTEGER(I4B) :: ii, n
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractPolynomialSpace3DDeallocate(obj)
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
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%Deallocate()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
INTEGER(I4B) :: ii, n
REAL(DFP), ALLOCATABLE :: V(:, :)
INTEGER(I4B), ALLOCATABLE :: ipiv(:), degree(:, :)
INTEGER(I4B) :: info
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
INTEGER(I4B) :: nterms
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

n = SIZE(x, 2)

#ifdef DEBUG_VER
nterms = SIZE(LagrangeDegree(order=order, elemType=elemType), 1)
CALL AssertError2(n, nterms, myName, &
                  "a=SIZE(x, 2), b=number of terms of order, elemType")
IF (n .NE. nterms) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL obj%Deallocate()
ALLOCATE (V(n, n), ipiv(n), degree(n, 3))
ipiv = 0_I4B
degree = LagrangeDegree(order=order, elemType=elemType)
V = LagrangeVandermonde(order=order, xij=x, elemType=elemType)
CALL GetLU(A=V, IPIV=ipiv, info=info)
CALL Inv(A=V, IPIV=ipiv, info=info)
CALL obj%SetParam(n=order)
ALLOCATE (obj%x(n))
DO ii = 1, n
  obj%x(ii) = Polynomial3D( &
    & coeff=V(:, ii), &
    & degree=degree, &
    & varname1=varname1, &
    & varname2=varname2, &
    & varname3=varname3)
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
!                                                            LagrangeSpace3D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace3D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace3D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate( &
  & order=order, &
  & x=x, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace3D1

!----------------------------------------------------------------------------
!                                                    LagrangeSpace3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace3D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace3D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate( &
  & order=order, &
  & x=x, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace3D_Pointer1

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
INTEGER(I4B) :: n, ii
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractPolynomialSpace3DDisplay(obj=obj, msg=msg, unitno=unitno)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  CALL Display(n, "Total Basis=", unitno=unitno)
  DO ii = 1, n
    CALL obj%x(ii)%Display( &
      & msg="N("//ToString(ii)//")=", &
      & unitno=unitno)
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

ans = 0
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
isok = (i .GE. 1) .AND. (i .LE. obj%GetTotalBasis())
CALL AssertError1(isok, myName, &
                  "i is not between 1 and the number of basis functions")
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
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
