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

SUBMODULE(LagrangeSpace1D_Class) Methods
USE AbstractPolynomialSpace1D_Class, ONLY: &
  AbstractPolynomialSpace1DDeallocate
USE AbstractPolynomialSpace1D_Class, ONLY: AbstractPolynomialSpace1DDisplay
USE ArangeUtility, ONLY: Arange
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GE_LUMethods, ONLY: GetLU
USE GE_LUMethods, ONLY: Inv
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Polynomial1D_Class, ONLY: Polynomial1D
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LagrangeSpace1D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Deallocate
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

CALL AbstractPolynomialSpace1DDeallocate(obj)
IF (ALLOCATED(obj%x)) THEN
  n = SIZE(obj%x)
  DO ii = 1, n
    CALL obj%x(ii)%DEALLOCATE()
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

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

INTEGER(I4B) :: ii, n
REAL(DFP), ALLOCATABLE :: V(:, :)
INTEGER(I4B), ALLOCATABLE :: ipiv(:), degree(:)
INTEGER(I4B) :: info

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! Free the old basis, so that Initiate can be called again
CALL obj%DEALLOCATE()

n = SIZE(x)

#ifdef DEBUG_VER
CALL AssertError2(n, order + 1_I4B, myName, &
                  'SIZE(x) must be order + 1')

! The Vandermonde matrix is not square, so leave the space empty
IF (n .NE. order + 1_I4B) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ALLOCATE (V(n, n), ipiv(n), degree(n))
degree = Arange(0_I4B, order, 1_I4B)
ipiv = 0_I4B
V = VandermondeMatrix(order=order, x=x)
CALL GetLU(A=V, IPIV=ipiv, info=info)
CALL Inv(A=V, IPIV=ipiv, info=info)

CALL obj%SetParam(n=order)
ALLOCATE (obj%x(n))

DO ii = 1, n
  obj%x(ii) = Polynomial1D(coeff=V(:, ii), degree=degree, &
                           varname=varname)
  ! Polynomial1D sets the name of its monomials only
  obj%x(ii)%varname = TRIM(varname)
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
!                                                            LagrangeSpace1D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace1D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace1D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate(order=order, x=x, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace1D1

!----------------------------------------------------------------------------
!                                                    LagrangeSpace1D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LagrangeSpace1D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_LagrangeSpace1D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate(order=order, x=x, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_LagrangeSpace1D_Pointer1

!----------------------------------------------------------------------------
!                                                                    Display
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

CALL AbstractPolynomialSpace1DDisplay(obj=obj, msg=msg, unitno=unitno)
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

isok = (i .GE. 1_I4B) .AND. (i .LE. obj%GetTotalBasis())
CALL AssertError1(isok, myName, &
                  'i must be between 1 and the number of basis polynomials')

! There is no such polynomial, so return an empty one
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
