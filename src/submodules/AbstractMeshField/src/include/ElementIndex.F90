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

!----------------------------------------------------------------------------
!                                                                ElementIndex
!----------------------------------------------------------------------------

!> Index of the data block of an element
!
! A constant field has one block, index 1. A local element number is the
! index itself, so the mesh is not called. Otherwise the mesh converts the
! global element number to the local one.

FUNCTION ElementIndex(obj, globalElement, islocal) RESULT(ans)
  CLASS(AbstractMeshField_), INTENT(IN) :: obj
  !! mesh field
  INTEGER(I4B), INTENT(IN) :: globalElement
  !! global element number, or local element number if islocal is true
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
  !! if true, globalElement is a local element number
  INTEGER(I4B) :: ans
  !! index of the block of the element

  LOGICAL(LGT) :: isLocalNumber

  IF (obj%fieldType .EQ. TypeField%constant) THEN
    ans = 1
    RETURN
  END IF

  isLocalNumber = .FALSE.
  IF (PRESENT(islocal)) isLocalNumber = islocal

  IF (isLocalNumber) THEN
    ans = globalElement
  ELSE
    ans = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                      islocal=islocal)
  END IF
END FUNCTION ElementIndex
