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
!

SUBMODULE(BasisOpt_Class) IOMethods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE MdEncode_Method, ONLY: React_EndTabItem
USE MdEncode_Method, ONLY: React_StartTabItem
USE MdEncode_Method, ONLY: React_StartTabs
USE ReferenceElement_Method, ONLY: ElementName
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "BasisOpt_Class@IOMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)

CALL Display(obj%isInit, msg="isInit: ", unitno=unitno)
IF (.NOT. obj%isInit) RETURN

CALL Display(obj%firstCall, msg="firstCall: ", unitno=unitno)
CALL Display(obj%isIsotropicOrder, msg="isIsotropicOrder: ", unitno=unitno)
CALL Display(obj%isAnisotropicOrder, msg="isAnisotropicOrder: ", &
             unitno=unitno)
CALL Display(obj%isIpType, msg="isIpType: ", unitno=unitno)
CALL Display(obj%isEdgeOrder, msg="isEdgeOrder: ", unitno=unitno)
CALL Display(obj%isFaceOrder, msg="isFaceOrder: ", unitno=unitno)
CALL Display(obj%isCellOrder, msg="isCellOrder: ", unitno=unitno)
CALL Display(obj%isEdgeOrient, msg="isEdgeOrient: ", unitno=unitno)
CALL Display(obj%isFaceOrient, msg="isFaceOrient: ", unitno=unitno)
CALL Display(obj%isCellOrient, msg="isCellOrient: ", unitno=unitno)
CALL Display(obj%isBrokenSpace, msg="isBrokenSpace: ", unitno=unitno)

CALL Display(obj%tdof, msg="tdof: ", unitno=unitno)
CALL Display(obj%nsd, msg="nsd: ", unitno=unitno)
CALL Display(obj%xidim, msg="xidim: ", unitno=unitno)
CALL Display(obj%topoType, msg="topoType: ", unitno=unitno)
CALL Display(obj%elemType, msg="elemType: ", unitno=unitno)
CALL Display(obj%elemIndx, msg="elemIndx: ", unitno=unitno)
CALL Display(obj%feType, msg="feType: ", unitno=unitno)

CALL Display(obj%tEdgeOrder, msg="tEdgeOrder: ", unitno=unitno)
CALL Display(obj%tFaceOrder, msg="tFaceOrder: ", unitno=unitno)
CALL Display(obj%tCellOrder, msg="tCellOrder: ", unitno=unitno)

CALL Display(obj%transformType, msg="transformType: ", unitno=unitno)
CALL Display(obj%ipType, msg="ipType: ", unitno=unitno)
CALL Display(obj%order, msg="order: ", unitno=unitno)
CALL Display(obj%anisoOrder, msg="anisoOrder: ", unitno=unitno)

isok = obj%isEdgeOrder .AND. (obj%tEdgeOrder .GT. 0_I4B)
IF (isok) THEN
  CALL Display(obj%edgeOrder(1:obj%tEdgeOrder), msg="edgeOrder: ", &
               unitno=unitno)
END IF

isok = obj%isEdgeOrient .AND. (obj%tEdgeOrder .GT. 0_I4B)
IF (isok) THEN
  CALL Display(obj%edgeOrient(:obj%tEdgeOrder), msg="edgeOrient: ", &
               unitno=unitno)
END IF

isok = obj%isFaceOrder .AND. (obj%tFaceOrder .GT. 0_I4B)
IF (isok) THEN
  CALL Display(obj%faceOrder(1:3, 1:obj%tFaceOrder), msg="faceOrder: ", &
               unitno=unitno)
END IF

isok = obj%isFaceOrient .AND. (obj%tFaceOrder .GT. 0_I4B)
IF (isok) THEN
  CALL Display(obj%faceOrient(1:3, 1:obj%tFaceOrder), msg="faceOrient: ", &
               unitno=unitno)
END IF

isok = (obj%tCellOrder .GT. 0_I4B) .AND. obj%isCellOrder
IF (isok) THEN
  CALL Display(obj%cellOrder(1:obj%tCellOrder), msg="cellOrder: ", &
               unitno=unitno)
END IF

isok = obj%isCellOrient .AND. (obj%tCellOrder .GT. 0_I4B)
IF (isok) THEN
  CALL Display(obj%CellOrient(1:obj%tCellOrder), msg="cellOrient: ", &
               unitno=unitno)
END IF

CALL Display(obj%dofType, msg="dofType: ", unitno=unitno)
CALL Display(obj%basisType, msg="basisType: ", unitno=unitno)
CALL Display(obj%alpha, msg="alpha: ", unitno=unitno)
CALL Display(obj%beta, msg="beta: ", unitno=unitno)
CALL Display(obj%lambda, msg="lambda: ", unitno=unitno)
CALL Display(obj%refElemDomain, msg="refElemDomain: ", unitno=unitno)
CALL Display(obj%baseContinuity, msg="baseContinuity: ", unitno=unitno)
CALL Display(obj%baseInterpolation, msg="baseInterpolation: ", unitno=unitno)
CALL Display(obj%refelemCoord, msg="refelemCoord: ", unitno=unitno)

isok = ALLOCATED(obj%coeff)
CALL Display(isok, msg="obj%coeff allocated: ", unitno=unitno)
IF (isok) THEN
  CALL Display(SHAPE(obj%coeff), msg="obj%coeff shape: ", unitno=unitno)
END IF

isok = ALLOCATED(obj%facetCoeff)
CALL Display(isok, msg="obj%facetCoeff allocated: ", unitno=unitno)
IF (isok) THEN
  CALL Display(SHAPE(obj%facetCoeff), msg="obj%facetCoeff shape: ", &
               unitno=unitno)
END IF

isok = ALLOCATED(obj%xij)
CALL Display(isok, msg="obj%xij allocated: ", unitno=unitno)
IF (isok) THEN
  CALL Display(SHAPE(obj%xij), msg="obj%xij shape: ", unitno=unitno)
END IF

isok = ALLOCATED(obj%xx)
CALL Display(isok, msg="obj%xx allocated: ", unitno=unitno)
IF (isok) THEN
  CALL Display(SHAPE(obj%xx), msg="obj%xx shape: ", unitno=unitno)
END IF

isok = ALLOCATED(obj%temp)
CALL Display(isok, msg="obj%temp allocated: ", unitno=unitno)
IF (isok) THEN
  CALL Display(SHAPE(obj%temp), msg="obj%temp shape: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CALL obj%quadOpt%Display(msg="quadOpt: ", unitno=unitno)

END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                    MdEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MdEncode
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MdEncode"
#endif

INTEGER(I4B), PARAMETER :: jj = 21
TYPE(String) :: rowTitle(jj), colTitle(1), astr(jj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

colTitle(1) = ""
rowTitle(1) = "**nsd**"; astr(1) = ToString(obj%nsd)
rowTitle(2) = "**feType**"; astr(2) = ToString(obj%feType)
rowTitle(3) = "**elemType**"; astr(3) = ElementName(obj%elemType)
rowTitle(4) = "**ipType**"; astr(4) = ToString(obj%ipType)
rowTitle(5) = "**basisType**"; astr(5) = ToString(obj%basisType)
rowTitle(6) = "**alpha**"; astr(6) = ToString(obj%alpha)
rowTitle(7) = "**beta**"; astr(7) = ToString(obj%beta)
rowTitle(8) = "**lambda**"; astr(8) = ToString(obj%lambda)
rowTitle(9) = "**dofType**"; astr(9) = ToString(obj%dofType)
rowTitle(10) = "**transformType**"; astr(10) = ToString(obj%transformType)
rowTitle(11) = "**baseContinuity**"; astr(11) = obj%baseContinuity
rowTitle(12) = "**baseInterpolation**"
astr(12) = obj%baseInterpolation
rowTitle(13) = "**refElemDomain**"; astr(13) = obj%refElemDomain
rowTitle(14) = "**isIsotropicOrder**"; astr(14) = &
 ToString(obj%isIsotropicOrder)
rowTitle(15) = "**isAnisotropicOrder**"; astr(15) = &
 ToString(obj%isAnisotropicOrder)
rowTitle(16) = "**isEdgeOrder**"; astr(16) = ToString(obj%isEdgeOrder)
rowTitle(17) = "**isFaceOrder**"; astr(17) = ToString(obj%isFaceOrder)
rowTitle(18) = "**isCellOrder**"; astr(18) = ToString(obj%isCellOrder)

rowTitle(19) = "**edgeOrder**"
astr(19) = GetOrderText(order=obj%edgeOrder, tsize=obj%tEdgeOrder, &
                        isOrder=obj%isEdgeOrder)

rowTitle(20) = "**faceOrder**"
astr(20) = GetFaceOrderText(order=obj%faceOrder, tface=obj%tFaceOrder, &
                            isOrder=obj%isFaceOrder)

rowTitle(21) = "**cellOrder**"
astr(21) = GetOrderText(order=obj%cellOrder, tsize=obj%tCellOrder, &
                        isOrder=obj%isCellOrder)

ans = MdEncode(val=astr(1:21), rh=rowTitle(1:21), ch=colTitle)//char_lf

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_MdEncode

!----------------------------------------------------------------------------
!                                                                    ReactEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReactEncode
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReactEncode"
#endif

INTEGER(I4B), PARAMETER :: jj = 21
TYPE(String) :: rowTitle(jj), colTitle(1), astr(jj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

colTitle(1) = ""
rowTitle(1) = "**nsd**"
astr(1) = ToString(obj%nsd)

rowTitle(2) = "**feType**"
astr(2) = ToString(obj%feType)

rowTitle(3) = "**elemType**"
astr(3) = ElementName(obj%elemType)

rowTitle(4) = "**ipType**"
astr(4) = ToString(obj%ipType)

rowTitle(5) = "**basisType**"
astr(5) = ToString(obj%basisType)

rowTitle(6) = "**alpha**"
astr(6) = ToString(obj%alpha)

rowTitle(7) = "**beta**"
astr(7) = ToString(obj%beta)

rowTitle(8) = "**lambda**"
astr(8) = ToString(obj%lambda)

rowTitle(9) = "**dofType**"
astr(9) = ToString(obj%dofType)

rowTitle(10) = "**transformType**"
astr(10) = ToString(obj%transformType)

rowTitle(11) = "**baseContinuity**"
astr(11) = obj%baseContinuity

rowTitle(12) = "**baseInterpolation**"
astr(12) = obj%baseInterpolation

rowTitle(13) = "**refElemDomain**"
astr(13) = obj%refElemDomain

rowTitle(14) = "**isIsotropicOrder**"
astr(14) = ToString(obj%isIsotropicOrder)

rowTitle(15) = "**isAnisotropicOrder**"
astr(15) = ToString(obj%isAnisotropicOrder)

rowTitle(16) = "**isEdgeOrder**"
astr(16) = ToString(obj%isEdgeOrder)

rowTitle(17) = "**isFaceOrder**"
astr(17) = ToString(obj%isFaceOrder)

rowTitle(18) = "**isCellOrder**"
astr(18) = ToString(obj%isCellOrder)

rowTitle(19) = "**edgeOrder**"
astr(19) = GetOrderText(order=obj%edgeOrder, tsize=obj%tEdgeOrder, &
                        isOrder=obj%isEdgeOrder)

rowTitle(20) = "**faceOrder**"
astr(20) = GetFaceOrderText(order=obj%faceOrder, tface=obj%tFaceOrder, &
                            isOrder=obj%isFaceOrder)

rowTitle(21) = "**cellOrder**"
astr(21) = GetOrderText(order=obj%cellOrder, tsize=obj%tCellOrder, &
                        isOrder=obj%isCellOrder)

ans = React_StartTabs()//char_lf
ans = ans//React_StartTabItem(VALUE="0", label="Finite Element")//char_lf// &
      MdEncode(val=astr(1:21), rh=rowTitle(1:21), ch=colTitle)//char_lf// &
      React_EndTabItem()//char_lf

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ReactEncode

!----------------------------------------------------------------------------
!                                                               GetOrderText
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Text of the active edge or cell orders
!
! Returns the first `tsize` entries of `order`, for example `2, 3`.
! The text is blank if the orders are not set or `tsize` is zero.

FUNCTION GetOrderText(order, tsize, isOrder) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order(:)
  !! Edge or cell orders
  INTEGER(I4B), INTENT(IN) :: tsize
  !! Number of active entries of `order`
  LOGICAL(LGT), INTENT(IN) :: isOrder
  !! True if the orders are set
  CHARACTER(:), ALLOCATABLE :: ans
  !! Text of the active orders

  LOGICAL(LGT) :: isok

  ans = " "
  isok = isOrder .AND. (tsize .GT. 0_I4B)
  IF (isok) ans = ToString(order(1:tsize))
END FUNCTION GetOrderText

!----------------------------------------------------------------------------
!                                                           GetFaceOrderText
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Text of the active face orders
!
! Returns one group for each active face, for example
! `(2, 2, 2), (3, 3, 3)`.
! The text is blank if the orders are not set or `tface` is zero.

FUNCTION GetFaceOrderText(order, tface, isOrder) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order(:, :)
  !! Face orders, three rows and one column for each face
  INTEGER(I4B), INTENT(IN) :: tface
  !! Number of active faces
  LOGICAL(LGT), INTENT(IN) :: isOrder
  !! True if the face orders are set
  CHARACTER(:), ALLOCATABLE :: ans
  !! Text of the active face orders

  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  ans = " "
  isok = isOrder .AND. (tface .GT. 0_I4B)
  IF (.NOT. isok) RETURN

  ans = "("//ToString(order(1:3, 1))//")"
  DO ii = 2, tface
    ans = ans//", ("//ToString(order(1:3, ii))//")"
  END DO
END FUNCTION GetFaceOrderText

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods
