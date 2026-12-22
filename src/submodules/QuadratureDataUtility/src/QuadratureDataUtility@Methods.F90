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

SUBMODULE(QuadratureDataUtility) Methods
#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
#endif
USE GlobalData, ONLY: INT8
IMPLICIT NONE

INTEGER(INT8), PARAMETER :: VTK_VERTEX = 1_INT8

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "QuadratureDataUtility@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                    GetQuadratureCellValue_
!----------------------------------------------------------------------------

MODULE PROCEDURE GetQuadratureCellValue_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetQuadratureCellValue_()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ncomp, nelem, iel, ips
REAL(DFP) :: total

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ncomp = SIZE(val, 1)
nelem = SIZE(nips)

#ifdef DEBUG_VER
isok = ALL(SHAPE(ans) .GE. [ncomp, nelem])
CALL AssertError1(isok, myName, &
                  'ans is too small; its size must be at least ('// &
                  ToString(ncomp)//', '//ToString(nelem)//')')

isok = SIZE(val, 3) .GE. nelem .AND. ALL(nips .LE. SIZE(val, 2))
CALL AssertError1(isok, myName, 'val is too small for nips')

IF (PRESENT(weight)) THEN
  isok = SIZE(weight, 2) .GE. nelem .AND. ALL(nips .LE. SIZE(weight, 1))
  CALL AssertError1(isok, myName, 'weight is too small for nips')
END IF
#endif

elemLoop: DO iel = 1, nelem
  ans(1:ncomp, iel) = 0.0_DFP
  IF (nips(iel) .EQ. 0) CYCLE elemLoop

  IF (PRESENT(weight)) THEN
    total = 0.0_DFP
    DO ips = 1, nips(iel)
      total = total + weight(ips, iel)
      ans(1:ncomp, iel) = ans(1:ncomp, iel) + &
                          weight(ips, iel) * val(1:ncomp, ips, iel)
    END DO

  ELSE
    total = REAL(nips(iel), DFP)
    DO ips = 1, nips(iel)
      ans(1:ncomp, iel) = ans(1:ncomp, iel) + val(1:ncomp, ips, iel)
    END DO
  END IF

#ifdef DEBUG_VER
  isok = ABS(total) .GT. 0.0_DFP
  CALL AssertError1(isok, myName, &
                    'the sum of the weights is zero for the local '// &
                    'element '//ToString(iel))
#endif

  ans(1:ncomp, iel) = ans(1:ncomp, iel) / total
END DO elemLoop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE GetQuadratureCellValue_

!----------------------------------------------------------------------------
!                                                   WriteQuadraturePointGrid
!----------------------------------------------------------------------------

MODULE PROCEDURE WriteQuadraturePointGrid
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "WriteQuadraturePointGrid()"
#endif

REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B) :: tpoints, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tpoints = SUM(nips)
ALLOCATE (points(3, tpoints))
CALL PackQuadratureData(ans=points, val=coord, nips=nips)

! Cell ii has the single point ii - 1
CALL file%WriteUnstructuredGrid( &
  points=points, connectivity=[(ii, ii=0, tpoints - 1)], &
  offsets=[(ii, ii=0, tpoints)], types=[(VTK_VERTEX, ii=1, tpoints)])

DEALLOCATE (points)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE WriteQuadraturePointGrid

!----------------------------------------------------------------------------
!                                                   WriteQuadraturePointData
!----------------------------------------------------------------------------

MODULE PROCEDURE WriteQuadraturePointData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "WriteQuadraturePointData()"
#endif

REAL(DFP), ALLOCATABLE :: VALUE(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (VALUE(SIZE(val, 1), SUM(nips)))
CALL PackQuadratureData(ans=VALUE, val=val, nips=nips)

CALL file%WritePointData(name=name, VALUE=VALUE)

DEALLOCATE (VALUE)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE WriteQuadraturePointData

!----------------------------------------------------------------------------
!                                                    WriteQuadratureCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE WriteQuadratureCellData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "WriteQuadratureCellData()"
#endif

REAL(DFP), ALLOCATABLE :: vals(:, :)
INTEGER(I4B) :: iel, tcells

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (vals(SIZE(val, 1), SIZE(nips)))
CALL GetQuadratureCellValue_(ans=vals, val=val, nips=nips, weight=weight)

! The grid has no cell for an element without points
tcells = 0
DO iel = 1, SIZE(nips)
  IF (nips(iel) .GT. 0) THEN
    tcells = tcells + 1
    vals(:, tcells) = vals(:, iel)
  END IF
END DO

CALL file%WriteCellData(name=name, vals=vals(:, 1:tcells))

DEALLOCATE (vals)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE WriteQuadratureCellData

!----------------------------------------------------------------------------
!                                                         PackQuadratureData
!----------------------------------------------------------------------------

! Copy the columns of the quadrature points into ans, element by element.
! The columns ips > nips(iel) of val are not copied.
SUBROUTINE PackQuadratureData(ans, val, nips)
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! packed data, (ncomp, SUM(nips))
  REAL(DFP), INTENT(IN) :: val(:, :, :)
  !! data at the quadrature points, (ncomp, maxNips, nelem)
  INTEGER(I4B), INTENT(IN) :: nips(:)
  !! number of points of each element

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "PackQuadratureData()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: ncomp, iel, ips, tpoints

  ncomp = SIZE(ans, 1)

#ifdef DEBUG_VER
  isok = SIZE(val, 1) .GE. ncomp .AND. SIZE(val, 3) .GE. SIZE(nips) .AND. &
         ALL(nips .LE. SIZE(val, 2))
  CALL AssertError1(isok, myName, &
                    'the quadrature data is too small for nips')
#endif

  tpoints = 0
  DO iel = 1, SIZE(nips)
    DO ips = 1, nips(iel)
      tpoints = tpoints + 1
      ans(1:ncomp, tpoints) = val(1:ncomp, ips, iel)
    END DO
  END DO
END SUBROUTINE PackQuadratureData

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
