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

SUBMODULE(Topology_Class) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Line5
USE GlobalData, ONLY: Line6
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle
USE GlobalData, ONLY: Triangle10
USE GlobalData, ONLY: Triangle12
USE GlobalData, ONLY: Triangle15a
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE GlobalData, ONLY: Triangle9
USE MdEncode_Method, ONLY: MdEncode
USE ReferenceElement_Method, ONLY: ElementName
USE ReferenceElement_Method, ONLY: ElementTopology
USE String_Class, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Topology_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE topo_Initiate
obj%name = name
obj%nptrs = nptrs
obj%xiDimension = xiDimension
END PROCEDURE topo_Initiate

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
obj%name = 0
obj%xiDimension = 0
IF (ALLOCATED(obj%nptrs)) DEALLOCATE (obj%nptrs)
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
CALL Display(msg, unitno=unitno)
CALL Display("Element type : "//TRIM(ElementName(obj%name)), &
  & unitno=unitno)
CALL Display("xidimension : "//TRIM(ToString(obj%xiDimension)), &
  & unitno=unitno)

IF (ALLOCATED(obj%nptrs)) THEN
  CALL Display(obj%nptrs, "nptrs : ", unitno=unitno, orient="ROW")
ELSE
  CALL Display("nptrs : NOT ALLOCATED", unitno=unitno)
END IF
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                MdEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MdEncode
TYPE(String), ALLOCATABLE :: astr(:, :)
INTEGER(I4B) :: n, ii, jj
TYPE(String) :: rh(3), ch(1)

rh(1) = "Element type"
rh(2) = "Xidimension"
rh(3) = "Nptrs"
ch(1) = ""

IF (ALLOCATED(obj%nptrs)) THEN
  n = SIZE(obj%nptrs)
  CALL reallocate(astr, 3, n)
  astr(1, 1) = ElementName(obj%name)
  DO ii = 2, n
    astr(1, ii) = ""
  END DO

  astr(2, 1) = tostring(obj%xidimension)
  DO ii = 2, n
    astr(2, ii) = ""
  END DO

  DO ii = 1, n
    astr(3, ii) = tostring(obj%nptrs(ii))
  END DO

ELSE

  n = 1
  CALL reallocate(astr, 3, n)
  astr(1, 1) = ElementName(obj%name)
  astr(2, 1) = tostring(obj%xidimension)
  astr(3, 1) = "NOT ALLOCATED"

END IF

ans = MdEncode(val=astr, rh=rh, ch=ch)

IF (ALLOCATED(astr)) DEALLOCATE (astr)

END PROCEDURE obj_MdEncode

!----------------------------------------------------------------------------
!                                                                   Getnptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Getnptrs
IF (ALLOCATED(obj%nptrs)) THEN
  ans = obj%nptrs
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE obj_Getnptrs

!----------------------------------------------------------------------------
!                                                             Getxidimension
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Getxidimension
ans = obj%xiDimension
END PROCEDURE obj_Getxidimension

!----------------------------------------------------------------------------
!                                                                    GetName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetName
ans = obj%name
END PROCEDURE obj_GetName

!----------------------------------------------------------------------------
!                                                                     GetNNE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNNE
IF (ALLOCATED(obj%nptrs)) THEN
  ans = SIZE(obj%nptrs)
ELSE
  ans = 0_I4B
END IF
END PROCEDURE obj_GetNNE

!----------------------------------------------------------------------------
!                                                           GetFacetTopology
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetTopology
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetTopology()"
INTEGER(I4B) :: tfacet

CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')

SELECT CASE (ElementTopology(elemType))
CASE (Line)
  tfacet = 2
CASE (Triangle)
  tfacet = 3
CASE (Quadrangle, Tetrahedron)
  tfacet = 4
CASE (Prism, Pyramid)
  tfacet = 5
CASE (Hexahedron)
  tfacet = 6
CASE DEFAULT
  tfacet = 0
END SELECT

IF (SIZE(ans) .LT. tfacet) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: size of ans is '// &
                    ToString(SIZE(ans))//', but '//ElementName(elemType)// &
                    ' has '//ToString(tfacet)//' facets')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

SELECT CASE (elemType)
CASE (Line2)
  ans(1)%nptrs = nptrs(1:1)
  ans(1)%name = point
  ans(1)%xidimension = 0

  ans(2)%nptrs = nptrs(2:2)
  ans(2)%name = point
  ans(2)%xidimension = 0
CASE (Triangle3)
  ans(1)%nptrs = nptrs([1, 2])
  ans(2)%nptrs = nptrs([2, 3])
  ans(3)%nptrs = nptrs([3, 1])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line2
CASE (Quadrangle4)
  ans(1)%nptrs = nptrs([1, 2])
  ans(2)%nptrs = nptrs([2, 3])
  ans(3)%nptrs = nptrs([3, 4])
  ans(4)%nptrs = nptrs([4, 1])
  ans(1:)%xidimension = 1
  ans(1:)%name = line2
CASE (Tetrahedron4)
  ans(1)%nptrs = nptrs([1, 2, 3])
  ans(2)%nptrs = nptrs([3, 1, 4])
  ans(3)%nptrs = nptrs([4, 2, 3])
  ans(4)%nptrs = nptrs([1, 2, 4])
  ans(:)%xidimension = 2
  ans(:)%name = Triangle3
CASE (Hexahedron8)
  ans(1)%nptrs = nptrs([1, 4, 3, 2])
  ans(2)%nptrs = nptrs([1, 5, 8, 4])
  ans(3)%nptrs = nptrs([5, 6, 7, 8])
  ans(4)%nptrs = nptrs([2, 3, 7, 6])
  ans(5)%nptrs = nptrs([3, 4, 8, 7])
  ans(6)%nptrs = nptrs([1, 2, 6, 5])
  ans(:)%xidimension = 2
  ans(:)%name = Quadrangle4
CASE (Prism6)
  ans(1)%nptrs = nptrs([5, 4, 1, 2])
  ans(2)%nptrs = nptrs([4, 6, 3, 1])
  ans(3)%nptrs = nptrs([2, 3, 6, 5])
  ans(4)%nptrs = nptrs([1, 3, 2])
  ans(5)%nptrs = nptrs([4, 5, 6])
  ans(:)%xidimension = 2
  ans(1:3)%name = Quadrangle4
  ans(4:5)%name = Triangle3
CASE (Pyramid5)
  ans(1)%nptrs = nptrs([1, 2, 5])
  ans(2)%nptrs = nptrs([2, 3, 5])
  ans(3)%nptrs = nptrs([3, 4, 5])
  ans(4)%nptrs = nptrs([1, 5, 4])
  ans(5)%nptrs = nptrs([4, 3, 2, 1])
  ans(:)%xidimension = 2
  ans(1:4)%name = Triangle3
  ans(5)%name = Quadrangle4
CASE (Line3)
  ans(1)%nptrs = nptrs([1])
  ans(1)%name = point
  ans(1)%xidimension = 0
  ans(2)%nptrs = nptrs([2])
  ans(2)%name = point
  ans(2)%xidimension = 0
CASE (Triangle6)
  ans(1)%nptrs = nptrs([1, 2, 4])
  ans(2)%nptrs = nptrs([2, 3, 5])
  ans(3)%nptrs = nptrs([3, 1, 6])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line3
CASE (Quadrangle9)
  ans(1)%nptrs = nptrs([1, 2, 5])
  ans(2)%nptrs = nptrs([2, 3, 6])
  ans(3)%nptrs = nptrs([3, 4, 7])
  ans(4)%nptrs = nptrs([4, 1, 8])
  ans(1:)%xidimension = 1
  ans(1:)%name = line3
CASE (Quadrangle16)
  ans(1)%nptrs = nptrs([1, 2, 5, 6])
  ans(2)%nptrs = nptrs([2, 3, 7, 8])
  ans(3)%nptrs = nptrs([3, 4, 9, 10])
  ans(4)%nptrs = nptrs([4, 1, 11, 12])
  ans(1:)%xidimension = 1
  ans(1:)%name = line4
CASE (Quadrangle8)
  ans(1)%nptrs = nptrs([1, 2, 5])
  ans(2)%nptrs = nptrs([2, 3, 6])
  ans(3)%nptrs = nptrs([3, 4, 7])
  ans(4)%nptrs = nptrs([4, 1, 8])
  ans(1:)%xidimension = 1
  ans(1:)%name = line3
CASE (Tetrahedron10)
  ans(1)%nptrs = nptrs([1, 2, 3, 5, 6, 7])
  ans(2)%nptrs = nptrs([3, 1, 4, 7, 8, 10])
  ans(3)%nptrs = nptrs([4, 2, 3, 9, 6, 10])
  ans(4)%nptrs = nptrs([1, 2, 4, 5, 9, 8])
  ans(:)%xidimension = 2
  ans(:)%name = Triangle6
CASE (Hexahedron20)
  ans(1)%nptrs = nptrs([1, 4, 3, 2, 10, 14, 12, 9])
  ans(2)%nptrs = nptrs([1, 5, 8, 4, 11, 18, 16, 10])
  ans(3)%nptrs = nptrs([5, 6, 7, 8, 17, 19, 20, 18])
  ans(4)%nptrs = nptrs([2, 3, 7, 6, 12, 15, 19, 13])
  ans(5)%nptrs = nptrs([3, 4, 8, 7, 14, 16, 20, 15])
  ans(6)%nptrs = nptrs([1, 2, 6, 5, 9, 13, 17, 11])
  ans(:)%xidimension = 2
  ans(:)%name = Quadrangle8
CASE (Hexahedron27)
  ans(1)%nptrs = nptrs([1, 4, 3, 2, 10, 14, 12, 9, 21])
  ans(2)%nptrs = nptrs([1, 5, 8, 4, 11, 18, 16, 10, 23])
  ans(3)%nptrs = nptrs([5, 6, 7, 8, 17, 19, 20, 18, 26])
  ans(4)%nptrs = nptrs([2, 3, 7, 6, 12, 15, 19, 13, 24])
  ans(5)%nptrs = nptrs([3, 4, 8, 7, 14, 16, 20, 15, 25])
  ans(6)%nptrs = nptrs([1, 2, 6, 5, 9, 13, 17, 11, 22])
  ans(:)%xidimension = 2
  ans(:)%name = Quadrangle9
CASE (Prism15)
  ans(1)%nptrs = nptrs([5, 4, 1, 2, 13, 9, 7, 11])
  ans(2)%nptrs = nptrs([4, 6, 3, 1, 14, 12, 8, 9])
  ans(3)%nptrs = nptrs([2, 3, 6, 5, 10, 12, 15, 11])
  ans(4)%nptrs = nptrs([1, 3, 2, 8, 10, 7])
  ans(5)%nptrs = nptrs([4, 5, 6, 13, 15, 14])
  ans(:)%xidimension = 2
  ans(1:3)%name = Quadrangle8
  ans(4:5)%name = Triangle6
CASE (Prism18)
  ans(1)%nptrs = nptrs([5, 4, 1, 2, 13, 9, 7, 11, 16])
  ans(2)%nptrs = nptrs([4, 6, 3, 1, 14, 12, 8, 9, 17])
  ans(3)%nptrs = nptrs([2, 3, 6, 5, 10, 12, 15, 11, 18])
  ans(4)%nptrs = nptrs([1, 3, 2, 8, 10, 7])
  ans(5)%nptrs = nptrs([4, 5, 6, 13, 15, 14])
  ans(:)%xidimension = 2
  ans(1:3)%name = Quadrangle9
  ans(4:5)%name = Triangle6
CASE (Pyramid13)
  ans(1)%nptrs = nptrs([1, 2, 5, 6, 10, 8])
  ans(2)%nptrs = nptrs([2, 3, 5, 9, 12, 10])
  ans(3)%nptrs = nptrs([3, 4, 5, 11, 13, 12])
  ans(4)%nptrs = nptrs([1, 5, 4, 8, 13, 7])
  ans(5)%nptrs = nptrs([4, 3, 2, 1, 11, 9, 6, 7])
  ans(:)%xidimension = 2
  ans(1:4)%name = Triangle6
  ans(5)%name = Quadrangle8
CASE (Pyramid14)
  ans(1)%nptrs = nptrs([1, 2, 5, 6, 10, 8])
  ans(2)%nptrs = nptrs([2, 3, 5, 9, 12, 10])
  ans(3)%nptrs = nptrs([3, 4, 5, 11, 13, 12])
  ans(4)%nptrs = nptrs([1, 5, 4, 8, 13, 7])
  ans(5)%nptrs = nptrs([4, 3, 2, 1, 11, 9, 6, 7, 13])
  ans(:)%xidimension = 2
  ans(1:4)%name = Triangle6
  ans(5)%name = Quadrangle9
CASE (Triangle9)
  ans(1)%nptrs = nptrs([1, 2, 4, 5])
  ans(2)%nptrs = nptrs([2, 3, 6, 7])
  ans(3)%nptrs = nptrs([3, 1, 8, 9])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line4
CASE (Triangle10)
  ans(1)%nptrs = nptrs([1, 2, 4, 5])
  ans(2)%nptrs = nptrs([2, 3, 6, 7])
  ans(3)%nptrs = nptrs([3, 1, 8, 9])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line4
CASE (Triangle12)
  ans(1)%nptrs = nptrs([1, 2, 4, 5, 6])
  ans(2)%nptrs = nptrs([2, 3, 7, 8, 9])
  ans(3)%nptrs = nptrs([3, 1, 10, 11, 12])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line5
CASE (Triangle15a)
  ans(1)%nptrs = nptrs([1, 2, 4, 5, 6])
  ans(2)%nptrs = nptrs([2, 3, 7, 8, 9])
  ans(3)%nptrs = nptrs([3, 1, 10, 11, 12])
  ans(1:3)%xidimension = 1
  ans(1:3)%name = line5
CASE (Line4)
  ans(1)%nptrs = nptrs([1])
  ans(1)%name = point
  ans(1)%xidimension = 0
  ans(2)%nptrs = nptrs([2])
  ans(2)%name = point
  ans(2)%xidimension = 0
CASE (Line5)
  ans(1)%nptrs = nptrs([1])
  ans(1)%name = point
  ans(1)%xidimension = 0
  ans(2)%nptrs = nptrs([2])
  ans(2)%name = point
  ans(2)%xidimension = 0
CASE (Line6)
  ans(1)%nptrs = nptrs([1])
  ans(1)%name = point
  ans(1)%xidimension = 0
  ans(2)%nptrs = nptrs([2])
  ans(2)%name = point
  ans(2)%xidimension = 0
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: no case found for elemType='// &
                    ToString(elemType)//' ('//ElementName(elemType)//')')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetTopology

END SUBMODULE Methods
