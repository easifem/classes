! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Implementation of get methods of RayleighDamping_

SUBMODULE(RayleighDamping_Class) GetMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "RayleighDamping_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_1()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
isok = obj%coeff%IsInitiated()
CALL AssertError1(isok, myName, "call Initiate or IMPORT first.")
CALL AssertError3(2, SIZE(ans, 1), myName, "a=2, b=SIZE(ans, 1)")
#endif

! an element without damping has an empty block (ncol = 0)
CALL obj%coeff%GetElementValue_(globalElement=iel, islocal=math%yes, &
                                ans=ans, nrow=nrow, ncol=ncol)
nrow = 2
END PROCEDURE obj_GetCoeff_1

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_2()"
#endif

REAL(DFP) :: ab(2, MAX(SIZE(alpha), 1))
INTEGER(I4B) :: nrow

#ifdef DEBUG_VER
CALL AssertError3(SIZE(alpha), SIZE(beta), myName, &
                  "a=SIZE(alpha), b=SIZE(beta)")
#endif

CALL obj%GetCoeff_(iel=iel, ans=ab, nrow=nrow, ncol=tsize)
alpha(1:tsize) = ab(1, 1:tsize)
beta(1:tsize) = ab(2, 1:tsize)
END PROCEDURE obj_GetCoeff_2

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_3()"
#endif

REAL(DFP) :: ab(2, MAX(alpha%capacity, 1))
INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
CALL CheckFEVariable(fevar=alpha, rank=fevaropt%scalar, myName=myName)
CALL CheckFEVariable(fevar=beta, rank=fevaropt%scalar, myName=myName)
CALL AssertError2(alpha%capacity, beta%capacity, myName, &
                  "a=alpha%capacity, b=beta%capacity")
#endif

CALL obj%GetCoeff_(iel=iel, ans=ab, nrow=nrow, ncol=ncol)
CALL SetScalar(fevar=alpha, vals=ab(1, 1:ncol))
CALL SetScalar(fevar=beta, vals=ab(2, 1:ncol))
END PROCEDURE obj_GetCoeff_3

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_4()"
#endif

REAL(DFP) :: ab(2, MAX(fevar%capacity / 2, 1))
INTEGER(I4B) :: nrow, ncol, ip

#ifdef DEBUG_VER
CALL CheckFEVariable(fevar=fevar, rank=fevaropt%vector, myName=myName)
#endif

CALL obj%GetCoeff_(iel=iel, ans=ab, nrow=nrow, ncol=ncol)

fevar%val(1:2) = math%zero
fevar%s(1) = 2
IF (ncol .LE. 1) THEN
  fevar%varType = fevaropt%constant
  fevar%tshape = 1
  fevar%len = 2
ELSE
  fevar%varType = fevaropt%space
  fevar%tshape = 2
  fevar%s(2) = ncol
  fevar%len = 2 * ncol
END IF
! component i at point ip sits at val(i + 2 * (ip - 1))
DO ip = 1, ncol
  fevar%val(2 * ip - 1:2 * ip) = ab(1:2, ip)
END DO
END PROCEDURE obj_GetCoeff_4

!----------------------------------------------------------------------------
!                                                                  SetScalar
!----------------------------------------------------------------------------

!> Values of a scalar quadrature variable: constant 0 for no values,
! constant for one value, space for more

SUBROUTINE SetScalar(fevar, vals)
  TYPE(FEVariable_), INTENT(INOUT) :: fevar
  REAL(DFP), INTENT(IN) :: vals(:)

  INTEGER(I4B) :: n

  n = SIZE(vals)
  fevar%tshape = 1
  fevar%varType = MERGE(fevaropt%space, fevaropt%constant, n .GT. 1)
  fevar%len = MAX(n, 1)
  fevar%s(1) = fevar%len
  fevar%val(1) = math%zero
  IF (n .GT. 0) fevar%val(1:n) = vals
END SUBROUTINE SetScalar

!----------------------------------------------------------------------------
!                                                            CheckFEVariable
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> A quadrature variable of the given rank with some capacity

SUBROUTINE CheckFEVariable(fevar, rank, myName)
  TYPE(FEVariable_), INTENT(IN) :: fevar
  INTEGER(I4B), INTENT(IN) :: rank
  CHARACTER(*), INTENT(IN) :: myName

  LOGICAL(LGT) :: isok

  CALL AssertError2(fevar%defineOn, fevaropt%quadrature, myName, &
                    "a=fevar%defineOn, b=quadrature")
  CALL AssertError2(fevar%rank, rank, myName, "a=fevar%rank, b=rank")
  isok = ALLOCATED(fevar%val) .AND. fevar%capacity .GT. 0
  CALL AssertError1(isok, myName, "initiate the FE variable first, "// &
                    "with a capacity.")
END SUBROUTINE CheckFEVariable
#endif

!----------------------------------------------------------------------------
!                                                                   IsActive
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsActive
ans = obj%isDamped
END PROCEDURE obj_IsActive

!----------------------------------------------------------------------------
!                                                         IsMassProportional
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsMassProportional
ans = obj%isAlpha
END PROCEDURE obj_IsMassProportional

!----------------------------------------------------------------------------
!                                                                  IsVarying
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsVarying
INTEGER(I4B) :: imat

ans = math%no
IF (.NOT. ALLOCATED(obj%matSpec)) RETURN
mat_loop: DO imat = 1, SIZE(obj%matSpec)
  IF (obj%matSpec(imat) .EQ. 0) CYCLE mat_loop
  ans = ans .OR. obj%spec(obj%matSpec(imat))%isVarying
END DO mat_loop
END PROCEDURE obj_IsVarying

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
