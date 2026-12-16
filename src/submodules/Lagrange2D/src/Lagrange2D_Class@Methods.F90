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

SUBMODULE(Lagrange2D_Class) Methods
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE Polynomial2D_Class, ONLY: Polynomial2D
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Lagrange2D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%Deallocate()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                  Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
INTEGER(I4B) :: npoints, ndof
#endif

REAL(DFP) :: coeff(SIZE(xij, 2))
INTEGER(I4B) :: degree(SIZE(xij, 2), 2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
npoints = SIZE(xij, 2)
ndof = LagrangeDOF(order=order, elemType=elemType)
CALL AssertError2(npoints, ndof, myName, &
                  "a=number of points in xij, "// &
                  "b=LagrangeDOF(order, elemType)")
IF (npoints .NE. ndof) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, xij=xij)
obj = Polynomial2D(coeff=coeff, degree=degree, varname1=varname1, &
                   varname2=varname2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                  Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

REAL(DFP) :: coeff(SIZE(v, 1))
INTEGER(I4B) :: degree(SIZE(v, 1), 2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, v=v, &
                      isVandermonde=.TRUE.)
obj = Polynomial2D(coeff=coeff, degree=degree, varname1=varname1, &
                   varname2=varname2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                  Initiate3
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate3()"
#endif

REAL(DFP) :: coeff(SIZE(v, 1))
INTEGER(I4B) :: degree(SIZE(v, 1), 2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, i=i, v=v, ipiv=ipiv)
obj = Polynomial2D(coeff=coeff, degree=degree, varname1=varname1, &
                   varname2=varname2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                                  Initiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate4()"
INTEGER(I4B) :: ndof
#endif

REAL(DFP) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
INTEGER(I4B) :: degree(SIZE(xij, 2), 2), n, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

n = SIZE(xij, 2)

#ifdef DEBUG_VER
ndof = LagrangeDOF(order=order, elemType=elemType)
CALL AssertError2(n, ndof, myName, &
                  "a=number of points in xij, "// &
                  "b=LagrangeDOF(order, elemType)")
IF (n .NE. ndof) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
coeff = LagrangeCoeff(order=order, elemType=elemType, xij=xij)

DO ii = 1, n
  obj(ii) = Polynomial2D(coeff=coeff(:, ii), degree=degree, &
                         varname1=varname1, varname2=varname2)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate4

!----------------------------------------------------------------------------
!                                                                Lagrange2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate1(i=i, xij=xij, order=order, varname1=varname1, &
                   varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D1

!----------------------------------------------------------------------------
!                                                                Lagrange2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate2(i=i, v=v, order=order, varname1=varname1, &
                   varname2=varname2, elemType=elemType, &
                   isVandermonde=.TRUE.)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D2

!----------------------------------------------------------------------------
!                                                                Lagrange2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate3(i=i, v=v, ipiv=ipiv, order=order, &
                   varname1=varname1, varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D3

!----------------------------------------------------------------------------
!                                                                Lagrange2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D4()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans(SIZE(xij, 2)))
CALL obj_Initiate4(obj=ans, xij=xij, order=order, varname1=varname1, &
                   varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D4

!----------------------------------------------------------------------------
!                                                        Lagrange2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate1(i=i, xij=xij, order=order, varname1=varname1, &
                   varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D_Pointer1

!----------------------------------------------------------------------------
!                                                        Lagrange2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D_Pointer2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D_Pointer2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate2(i=i, v=v, order=order, varname1=varname1, &
                   varname2=varname2, elemType=elemType, &
                   isVandermonde=.TRUE.)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D_Pointer2

!----------------------------------------------------------------------------
!                                                        Lagrange2D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Lagrange2D_Pointer3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Lagrange2D_Pointer3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate3(i=i, v=v, ipiv=ipiv, order=order, &
                   varname1=varname1, varname2=varname2, elemType=elemType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Lagrange2D_Pointer3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
