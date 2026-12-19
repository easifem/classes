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
USE FEVariable_Method, ONLY: FEVariableInitiate => Initiate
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
#endif

REAL(DFP) :: ab(2, MAX(SIZE(alpha), 1))
INTEGER(I4B) :: nrow

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  "call EvaluateCoeff or IMPORT first.")
CALL AssertError3(SIZE(alpha), SIZE(beta), myName, &
                  "a=SIZE(alpha), b=SIZE(beta)")
#endif

CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, ans=ab, &
                          nrow=nrow, ncol=tsize)
alpha(1:tsize) = ab(1, 1:tsize)
beta(1:tsize) = ab(2, 1:tsize)

END PROCEDURE obj_GetCoeff_1

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_2()"
#endif

REAL(DFP) :: ab(2, MAX(alpha%capacity, 1))
INTEGER(I4B) :: nrow, ncol, varType

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  "call EvaluateCoeff or IMPORT first.")
CALL CheckFEVariable(fevar=alpha, rank=fevaropt%scalar, myName=myName)
CALL CheckFEVariable(fevar=beta, rank=fevaropt%scalar, myName=myName)
CALL AssertError2(alpha%capacity, beta%capacity, myName, &
                  "a=alpha%capacity, b=beta%capacity")
#endif

CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, ans=ab, &
                          nrow=nrow, ncol=ncol)

! an element without damping gives one value 0
IF (ncol .EQ. 0) THEN
  ab(1:2, 1) = math%zero
  ncol = 1
END IF
varType = MERGE(fevaropt%space, fevaropt%constant, ncol .GT. 1)

! Initiate keeps the allocation of val when its capacity is enough
CALL FEVariableInitiate(obj=alpha, s=[ncol], &
                        defineon=fevaropt%quadrature, vartype=varType, &
                        rank=fevaropt%scalar, len=ncol, val=ab(1, 1:ncol))
CALL FEVariableInitiate(obj=beta, s=[ncol], defineon=fevaropt%quadrature, &
                        vartype=varType, rank=fevaropt%scalar, len=ncol, &
                        val=ab(2, 1:ncol))

END PROCEDURE obj_GetCoeff_2

!----------------------------------------------------------------------------
!                                                                  GetCoeff_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff_3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCoeff_3()"
#endif

INTEGER(I4B) :: ncol

#ifdef DEBUG_VER
CALL AssertError1(obj%IsInitiated(), myName, &
                  "call EvaluateCoeff or IMPORT first.")
CALL CheckFEVariable(fevar=fevar, rank=fevaropt%vector, myName=myName)
CALL AssertError3(2, fevar%capacity, myName, "a=2, b=fevar%capacity")
#endif

! the block [2, ncol] in column major order is the layout of a vector
! variable; Get_ copies it with its values, len and s
CALL obj%Get_(globalElement=iel, fevar=fevar, islocal=math%yes)
ncol = fevar%len / 2

IF (ncol .GT. 1) THEN
  fevar%varType = fevaropt%space
  fevar%tshape = 2
ELSE
  ! one column, or an element without damping ([0, 0])
  IF (ncol .EQ. 0) fevar%val(1:2) = math%zero
  fevar%varType = fevaropt%constant
  fevar%tshape = 1
  fevar%s(1) = 2
  fevar%len = 2
END IF

END PROCEDURE obj_GetCoeff_3

!----------------------------------------------------------------------------
!                                                            CheckFEVariable
!----------------------------------------------------------------------------

!> A quadrature variable of the given rank with some capacity

#ifdef DEBUG_VER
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
