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
! date: 2026-12-01
! summary: Implementation of get methods of MaterialPointProperty_

SUBMODULE(MaterialPointProperty_Class) GetMethods
USE ExceptionHandler_Class, ONLY: e

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MaterialPointProperty_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            GetElementProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElementProps
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElementProps()"
INTEGER(I4B) :: imat
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nc, ip

! no [START]/[END] messages: it runs for every element

#ifdef DEBUG_VER
CALL AssertError1(obj%isInit, myName, "call Initiate or IMPORT first.")
CALL AssertError3(nips, SIZE(ans, 2), myName, "a=nips, b=SIZE(ans, 2)")
#endif

CALL obj%props%GetElementValue_(globalElement=iel, islocal=math%yes, &
                                ans=ans, nrow=nrow, ncol=nc)

#ifdef DEBUG_VER
! the block of a material with a function of space has one column per point
isok = math%yes
imat = obj%elemMat(iel)
IF (imat .GT. 0) THEN
  IF (obj%mat(imat)%isInputVarying) isok = nips .LE. nc
END IF
CALL AssertError1(isok, myName, &
                  "nips is larger than the number of points of the "// &
                  "element in the field.")
#endif

! a block of one column holds the values of all points
IF (nc .EQ. 1) THEN
  point_loop: DO ip = 2, nips
    ans(1:nrow, ip) = ans(1:nrow, 1)
  END DO point_loop
END IF

ncol = nips
END PROCEDURE obj_GetElementProps

!----------------------------------------------------------------------------
!                                                             GetTotalPoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPoints
! no [START]/[END] messages: it is pure

ans = 1
IF (ALLOCATED(obj%nips)) ans = MAX(obj%nips(iel), 1)
END PROCEDURE obj_GetTotalPoints

!----------------------------------------------------------------------------
!                                                          GetTotalMaterials
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalMaterials
! no [START]/[END] messages: it is pure

ans = 0
IF (ALLOCATED(obj%mat)) ans = SIZE(obj%mat)
END PROCEDURE obj_GetTotalMaterials

!----------------------------------------------------------------------------
!                                                                  IsVarying
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsVarying
INTEGER(I4B) :: ii

ans = math%no
IF (.NOT. ALLOCATED(obj%mat)) RETURN

IF (PRESENT(imat)) THEN
  ans = MaterialVarying(obj%mat(imat), obj%isInit)
  RETURN
END IF

mat_loop: DO ii = 1, SIZE(obj%mat)
  ans = ans .OR. MaterialVarying(obj%mat(ii), obj%isInit)
END DO mat_loop

CONTAINS

  PURE FUNCTION MaterialVarying(rec, isInit) RESULT(isVarying)
    TYPE(MaterialPointRecord_), INTENT(IN) :: rec
    LOGICAL(LGT), INTENT(IN) :: isInit
    LOGICAL(LGT) :: isVarying

    ! no [START]/[END] messages: it is pure

    isVarying = rec%isInputVarying
    IF (isInit) isVarying = rec%isPropsVarying
  END FUNCTION MaterialVarying
END PROCEDURE obj_IsVarying

!----------------------------------------------------------------------------
!                                                                IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
! no [START]/[END] messages: it is pure

ans = obj%isInit
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
