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
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies a polynomial into another polynomial
!
! Use it as `obj = obj2`.
! It copies the degrees, coefficients, variable name and monomials of
! `obj2` into `obj`.
!
! If `obj2` has no terms, `obj` has no terms afterwards.
!
! Changes:
!   - 2026-12-16: An empty `obj2` clears `obj`
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Assign_test_1.F90)
! - [test 2](|classes|Polynomial1D/examples/Assign_test_2.F90)
!
! See also: [[func_AssignObjMono]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjObj( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the copy
  CLASS( Polynomial1D_ ), INTENT( IN ) :: obj2
  !! the polynomial to copy
END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assigns a monomial to a polynomial
!
! Use it as `obj = obj2`.
! The result has one term with coefficient 1.
! The degree and variable name come from `obj2`.
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjObj]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjMono( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the monomial
  CLASS( Monomial1D_ ), INTENT( IN ) :: obj2
  !! the monomial to assign
END SUBROUTINE func_AssignObjMono
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assigns an integer scalar to a polynomial
!
! Use it as `obj = obj2`.
! `func_AssignObjInt8` takes an 8-bit integer.
! `func_AssignObjInt16` takes a 16-bit integer.
! The result is a constant polynomial with one term of degree 0.
! Its coefficient is `obj2` converted to `REAL(DFP)`.
! The variable name is empty.
!
! The other integer and real kinds follow the same rule.
!
! Examples
!
! - [test 1](|classes|Polynomial1D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjObj]]

INTERFACE
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt8( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  INTEGER( Int8 ), INTENT( IN ) :: obj2
  !! the integer value to assign
END SUBROUTINE func_AssignObjInt8
!!
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt16( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  INTEGER( Int16 ), INTENT( IN ) :: obj2
  !! the integer value to assign
END SUBROUTINE func_AssignObjInt16
!!
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt32( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  INTEGER( Int32 ), INTENT( IN ) :: obj2
  !! the integer value to assign
END SUBROUTINE func_AssignObjInt32
!!
MODULE ELEMENTAL SUBROUTINE func_AssignObjInt64( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  INTEGER( Int64 ), INTENT( IN ) :: obj2
  !! the integer value to assign
END SUBROUTINE func_AssignObjInt64
!!
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal32( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  REAL( Real32), INTENT( IN ) :: obj2
  !! the real value to assign
END SUBROUTINE func_AssignObjReal32
!!
MODULE ELEMENTAL SUBROUTINE func_AssignObjReal64( obj, obj2 )
  CLASS( Polynomial1D_ ), INTENT( INOUT ) :: obj
  !! the polynomial that receives the constant
  REAL( Real64), INTENT( IN ) :: obj2
  !! the real value to assign
END SUBROUTINE func_AssignObjReal64
END INTERFACE
