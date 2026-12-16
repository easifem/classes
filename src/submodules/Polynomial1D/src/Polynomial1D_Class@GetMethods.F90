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

SUBMODULE(Polynomial1D_Class) GetMethods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE func_EvalScalar
  ans = DOT_PRODUCT( obj%coeff, x**(obj%degree) )
END PROCEDURE func_EvalScalar

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

MODULE PROCEDURE func_EvalVector
  INTEGER( I4B ) :: ii
  DO ii = 1, SIZE( ans )
    ans( ii ) = DOT_PRODUCT( obj%coeff, x(ii)**(obj%degree) )
  END DO
END PROCEDURE func_EvalVector

!----------------------------------------------------------------------------
!                                                                      Grad
!----------------------------------------------------------------------------

MODULE PROCEDURE func_EvalGradient
  INTEGER( I4B ) :: ii
  ans = 0.0_DFP
  IF( ALLOCATED( obj%x ) ) THEN
    DO ii = 1, SIZE( obj%x )
      ans = ans + obj%coeff(ii) * obj%x(ii)%EvalGradient(x)
    END DO
  END IF
END PROCEDURE func_EvalGradient

!----------------------------------------------------------------------------
!                                                                      Grad
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Grad
  INTEGER( I4B ) :: ii
  INTEGER( I4B ), ALLOCATABLE :: degree( : )
  REAL( DFP ), ALLOCATABLE :: coeff( : )
  !!
  ! The getters return arrays of size 0 if obj has no terms
  degree = obj%GetDegree()
  coeff = obj%GetCoeff()
  !!
  DO ii = 1, SIZE(degree)
    coeff(ii) = coeff(ii) * degree(ii)
    ! A constant term keeps degree 0, its coefficient is now 0
    IF (degree(ii) .NE. 0_I4B) degree(ii) = degree(ii) - 1_I4B
  END DO
  !!
  ans = Polynomial1D(coeff=coeff, degree=degree, &
                     varname=obj%varname%chars())
END PROCEDURE func_Grad

!----------------------------------------------------------------------------
!                                                            GetStringForUID
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetStringForUID
  INTEGER( I4B ) :: ii
  ans = ""
  IF( ALLOCATED( obj%x ) ) THEN
    DO ii = 1, SIZE( obj%x )
      ans = TRIM(ans) // TRIM(obj%x(ii)%GetStringForUID())
    END DO
  END IF
END PROCEDURE func_GetStringForUID

!----------------------------------------------------------------------------
!                                                                 GetDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetDegree
  !!
  IF( ALLOCATED( obj%x ) ) THEN
    ans = obj%degree
  ELSE
    ALLOCATE( ans( 0 ) )
  END IF
END PROCEDURE func_GetDegree

!----------------------------------------------------------------------------
!                                                          GetDisplayString
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetDisplayString
  INTEGER( I4B ) :: ii
  !!
  ans=""
  !!
  IF( ALLOCATED( obj%x ) ) THEN
    !!
    DO ii = 1, SIZE( obj%x )
      IF( obj%coeff( ii ) .APPROXEQ. 0.0_DFP ) THEN
        CYCLE
      ELSEIF( obj%coeff( ii ) .GT. 0.0_DFP ) THEN
        ans = TRIM( ans ) // "+" // &
          & TOSTRING(obj%coeff(ii)) // &
          & TRIM( obj%x(ii)%GetDisplayString() )
      ELSE
        ans = TRIM( ans ) // &
          & TOSTRING(obj%coeff(ii)) // &
          & TRIM( obj%x(ii)%GetDisplayString() )
      END IF
    END DO
    !!
  END IF
  !!
END PROCEDURE func_GetDisplayString

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetCoeff
  IF( ALLOCATED( obj%x ) ) THEN
    ans = obj%coeff
  ELSE
    ALLOCATE( ans( 0 ) )
  END IF
END PROCEDURE func_GetCoeff

!----------------------------------------------------------------------------
!                                                                 GetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE func_GetOrder
  INTEGER(I4B) :: ii
  !!
  ans = 0_I4B
  IF (.NOT. ALLOCATED(obj%degree)) RETURN
  !!
  ! The degrees are sorted: the last nonzero term has the largest degree
  DO ii = SIZE(obj%degree), 1, -1
    IF (ABS(obj%coeff(ii)) .GT. 0.0_DFP) THEN
      ans = obj%degree(ii)
      RETURN
    END IF
  END DO
END PROCEDURE func_GetOrder

END SUBMODULE GetMethods