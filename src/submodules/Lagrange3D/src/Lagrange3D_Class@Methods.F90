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

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBMODULE(Lagrange3D_Class) Methods
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE Polynomial3D_Class, ONLY: Polynomial3D
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Lagrange3D_Class@Methods.F90"
#endif

CONTAINS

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

MODULE PROCEDURE obj_Initiate1
REAL(DFP) :: coeff(SIZE(xij, 2))
INTEGER(I4B) :: degree(SIZE(xij, 2), 3)
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
INTEGER(I4B) :: npts, nterms
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
npts = SIZE(xij, 2)
nterms = SIZE(LagrangeDegree(order=order, elemType=elemType), 1)
CALL AssertError2(npts, nterms, myName, &
                  "a=SIZE(xij, 2), b=number of terms of order, elemType")
IF (npts .NE. nterms) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, xij=xij)

obj = Polynomial3D( &
  & coeff=coeff, &
  & degree=degree, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
REAL(DFP), DIMENSION(SIZE(v, 1)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(v, 1), 3) :: degree
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, v=v, &
  & isVandermonde=.TRUE.)

obj = Polynomial3D( &
  & coeff=coeff, &
  & degree=degree, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
REAL(DFP), DIMENSION(SIZE(v, 1)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(v, 1), 3) :: degree
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, v=v, ipiv=ipiv)

obj = Polynomial3D( &
  & coeff=coeff, &
  & degree=degree, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate4
REAL(DFP) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
INTEGER(I4B) :: degree(SIZE(xij, 2), 3), n, ii
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate4()"
INTEGER(I4B) :: nterms
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

n = SIZE(xij, 2)

#ifdef DEBUG_VER
nterms = SIZE(LagrangeDegree(order=order, elemType=elemType), 1)
CALL AssertError2(n, nterms, myName, &
                  "a=SIZE(xij, 2), b=number of terms of order, elemType")
IF (n .NE. nterms) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

CALL AssertError2(SIZE(obj), n, myName, "a=SIZE(obj), b=SIZE(xij, 2)")
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, xij=xij)

DO ii = 1, n
  obj(ii) = Polynomial3D( &
    & coeff=coeff(:, ii), &
    & degree=degree, &
    & varname1=varname1, &
    & varname2=varname2, &
    & varname3=varname3)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate4

!----------------------------------------------------------------------------
!                                                                 Lagrange3D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate1( &
  & i=i, &
  & xij=xij, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D1

!----------------------------------------------------------------------------
!                                                                 Lagrange3D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate2( &
  & i=i, &
  & v=v, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType, &
  & isVandermonde=.TRUE.)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D2

!----------------------------------------------------------------------------
!                                                                 Lagrange3D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate3( &
  & i=i, &
  & v=v, &
  & ipiv=ipiv, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D3

!----------------------------------------------------------------------------
!                                                                 Lagrange3D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D4()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans(SIZE(xij, 2)))
CALL obj_Initiate4( &
  & obj=ans, &
  & xij=xij, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D4

!----------------------------------------------------------------------------
!                                                         Lagrange3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate1( &
  & i=i, &
  & xij=xij, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D_Pointer1

!----------------------------------------------------------------------------
!                                                         Lagrange3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D_Pointer2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D_Pointer2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate2( &
  & i=i, &
  & v=v, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType, &
  & isVandermonde=.TRUE.)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D_Pointer2

!----------------------------------------------------------------------------
!                                                         Lagrange3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange3D_Pointer3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange3D_Pointer3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate3( &
  & i=i, &
  & v=v, &
  & ipiv=ipiv, &
  & order=order, &
  & varname1=varname1, &
  & varname2=varname2, &
  & varname3=varname3, &
  & elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange3D_Pointer3

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
