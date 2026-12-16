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
USE BaseMethod
USE PolynomialFactory
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LagrangeSpace3D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate
INTEGER(I4B) :: ii, n
CALL AbstractPolynomialSpace3DDeallocate(obj)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  DO ii = 1, n
    CALL obj%x(ii)%Deallocate()
  END DO
  DEALLOCATE (obj%x)
END IF
END PROCEDURE func_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Final
CALL obj%Deallocate()
END PROCEDURE func_Final

!----------------------------------------------------------------------------
!                                                            LagrangeSpace1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Initiate
INTEGER(I4B) :: ii, n, nsd
REAL(DFP), ALLOCATABLE :: V(:, :)
INTEGER(I4B), ALLOCATABLE :: ipiv(:), degree(:, :)
INTEGER(I4B) :: info
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Initiate()"
INTEGER(I4B) :: nterms
#endif
!!
n = SIZE(x, 2)
!!
#ifdef DEBUG_VER
nterms = SIZE(LagrangeDegree(order=order, elemType=elemType), 1)
CALL AssertError2(n, nterms, myName, &
                  "a=SIZE(x, 2), b=number of terms of order, elemType")
IF (n .NE. nterms) RETURN
#endif
!!
CALL obj%Deallocate()
ALLOCATE (V(n, n), ipiv(n), degree(n, 3))
ipiv = 0_I4B
degree = LagrangeDegree(order=order, elemType=elemType)
V = LagrangeVanderMonde(order=order, xij=x, elemType=elemType)
CALL GetLU(A=V, IPIV=ipiv, info=info)
CALL GETRI(A=V, IPIV=ipiv, info=info)
CALL obj%SetParam(n=order)
ALLOCATE (obj%x(n))
DO ii = 1, n
  obj%x(ii) = Polynomial3D( &
    & coeff=V(:, ii), &
    & degree=degree, &
    & varname3=varname3, &
    & varname2=varname2, &
    & varname1=varname1)
END DO
!!
IF (ALLOCATED(V)) DEALLOCATE (V)
IF (ALLOCATED(ipiv)) DEALLOCATE (ipiv)
IF (ALLOCATED(degree)) DEALLOCATE (degree)
!!
END PROCEDURE func_Initiate

!----------------------------------------------------------------------------
!                                                            LagrangeSpace3D
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeSpace3D1
CALL ans%Initiate( &
  & order=order, &
  & x=x, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)
END PROCEDURE LagrangeSpace3D1

!----------------------------------------------------------------------------
!                                                            LagrangeSpace3D
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeSpace3D_Pointer1
ALLOCATE (ans)
CALL ans%Initiate( &
  & order=order, &
  & x=x, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)
END PROCEDURE LagrangeSpace3D_Pointer1

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Display
INTEGER(I4B) :: n, ii
  !!
CALL AbstractPolynomialSpace3DDisplay(obj=obj, msg=msg, unitno=unitno)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  CALL Display(n, "Total Basis=", unitno=unitno)
  DO ii = 1, n
    CALL obj%x(ii)%Display( &
      & msg="N("//tostring(ii)//")=", &
      & unitno=unitno)
  END DO
END IF
END PROCEDURE func_Display

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
