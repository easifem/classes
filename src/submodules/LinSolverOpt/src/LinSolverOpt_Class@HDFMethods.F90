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

SUBMODULE(LinSolverOpt_Class) HDFMethods
USE BaseType, ONLY: math => TypeMathOpt
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinSolverOpt_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
LOGICAL(LGT) :: isok
#endif

CHARACTER(:), ALLOCATABLE :: strs, bools, ints, reals
TYPE(String) :: strval

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, "HDF5 file is not opened")

isok = hdf5%IsRead()
CALL AssertError1(isok, myName, &
                  "HDF5 file does not have read permission")
#endif

CALL obj%DEALLOCATE()

strs = TRIM(group)//"/StringR0"
bools = TRIM(group)//"/BoolR0"
ints = TRIM(group)//"/IntR0"
reals = TRIM(group)//"/RealR0"

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="engine", check=math%no)
IF (strval%LEN() .GT. 0) obj%engine = strval%chars()

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="solverName", check=math%no)
IF (strval%LEN() .GT. 0) obj%solverName = &
  obj%SolverNameToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="hybrid_i", check=math%no)
IF (strval%LEN() .GT. 0) obj%hybrid_i = &
  obj%SolverNameToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="preconditionOption", check=math%no)
IF (strval%LEN() .GT. 0) obj%preconditionOption = &
  obj%PrecondOptToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="p_name", check=math%no)
IF (strval%LEN() .GT. 0) obj%p_name = &
  obj%PrecondNameToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="convergenceIn", check=math%no)
IF (strval%LEN() .GT. 0) obj%convergenceIn = &
  obj%ConvergenceInToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="convergenceType", check=math%no)
IF (strval%LEN() .GT. 0) obj%convergenceType = &
  obj%ConvergenceTypeToInteger(strval%chars())

strval = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=strval, group=strs, &
                    fieldname="scale", check=math%no)
IF (strval%LEN() .GT. 0) obj%scale = &
  obj%ScaleToInteger(strval%chars())

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%relativeToRHS, group=bools, &
                    fieldname="relativeToRHS", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%initx_zeros, group=bools, &
                    fieldname="initx_zeros", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%saamg_unsym, group=bools, &
                    fieldname="saamg_unsym", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%adds, group=bools, &
                    fieldname="adds", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%maxIter, group=ints, &
                    fieldname="maxIter", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%krylovSubspaceSize, group=ints, &
                    fieldname="krylovSubspaceSize", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%bicgstab_ell, group=ints, &
                    fieldname="bicgstab_ell", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_lfil, group=ints, &
                    fieldname="ilu_lfil", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_mbloc, group=ints, &
                    fieldname="ilu_mbloc", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_fill, group=ints, &
                    fieldname="ilu_fill", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%hybrid_maxiter, group=ints, &
                    fieldname="hybrid_maxiter", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%hybrid_ell, group=ints, &
                    fieldname="hybrid_ell", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%hybrid_restart, group=ints, &
                    fieldname="hybrid_restart", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%is_m, group=ints, &
                    fieldname="is_m", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%adds_iter, group=ints, &
                    fieldname="adds_iter", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%rtol, group=reals, &
                    fieldname="rtol", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%atol, group=reals, &
                    fieldname="atol", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%sor_omega, group=reals, &
                    fieldname="sor_omega", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_droptol, group=reals, &
                    fieldname="ilu_droptol", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_permtol, group=reals, &
                    fieldname="ilu_permtol", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ilu_alpha, group=reals, &
                    fieldname="ilu_alpha", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%ssor_omega, group=reals, &
                    fieldname="ssor_omega", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%hybrid_tol, group=reals, &
                    fieldname="hybrid_tol", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%hybrid_omega, group=reals, &
                    fieldname="hybrid_omega", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%is_alpha, group=reals, &
                    fieldname="is_alpha", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%sainv_drop, group=reals, &
                    fieldname="sainv_drop", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%saamg_theta, group=reals, &
                    fieldname="saamg_theta", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%iluc_drop, group=reals, &
                    fieldname="iluc_drop", check=math%no)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%iluc_rate, group=reals, &
                    fieldname="iluc_rate", check=math%no)

obj%isInit = math%yes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

CHARACTER(:), ALLOCATABLE :: strs, bools, ints, reals
TYPE(String) :: dsetname, strval

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, "HDF5 file is not opened")

isok = hdf5%IsWrite()
CALL AssertError1(isok, myName, &
                  "HDF5 file does not have write permission")
#endif

strs = TRIM(group)//"/StringR0"
bools = TRIM(group)//"/BoolR0"
ints = TRIM(group)//"/IntR0"
reals = TRIM(group)//"/RealR0"

strval = TRIM(obj%engine)
dsetname = strs//"/engine"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = obj%SolverIntegerToName(obj%solverName)
dsetname = strs//"/solverName"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = obj%SolverIntegerToName(obj%hybrid_i)
dsetname = strs//"/hybrid_i"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = PrecondOptName(obj%preconditionOption)
dsetname = strs//"/preconditionOption"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = PrecondName(obj%p_name)
dsetname = strs//"/p_name"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = ConvergenceInName(obj%convergenceIn)
dsetname = strs//"/convergenceIn"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = ConvergenceTypeName(obj%convergenceType)
dsetname = strs//"/convergenceType"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

strval = ScaleName(obj%scale)
dsetname = strs//"/scale"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=strval)

dsetname = bools//"/relativeToRHS"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%relativeToRHS)

dsetname = bools//"/initx_zeros"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%initx_zeros)

dsetname = bools//"/saamg_unsym"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%saamg_unsym)

dsetname = bools//"/adds"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%adds)

dsetname = ints//"/maxIter"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%maxIter)

dsetname = ints//"/krylovSubspaceSize"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%krylovSubspaceSize)

dsetname = ints//"/bicgstab_ell"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%bicgstab_ell)

dsetname = ints//"/ilu_lfil"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_lfil)

dsetname = ints//"/ilu_mbloc"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_mbloc)

dsetname = ints//"/ilu_fill"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_fill)

dsetname = ints//"/hybrid_maxiter"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%hybrid_maxiter)

dsetname = ints//"/hybrid_ell"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%hybrid_ell)

dsetname = ints//"/hybrid_restart"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%hybrid_restart)

dsetname = ints//"/is_m"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%is_m)

dsetname = ints//"/adds_iter"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%adds_iter)

dsetname = reals//"/rtol"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%rtol)

dsetname = reals//"/atol"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%atol)

dsetname = reals//"/sor_omega"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%sor_omega)

dsetname = reals//"/ilu_droptol"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_droptol)

dsetname = reals//"/ilu_permtol"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_permtol)

dsetname = reals//"/ilu_alpha"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ilu_alpha)

dsetname = reals//"/ssor_omega"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%ssor_omega)

dsetname = reals//"/hybrid_tol"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%hybrid_tol)

dsetname = reals//"/hybrid_omega"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%hybrid_omega)

dsetname = reals//"/is_alpha"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%is_alpha)

dsetname = reals//"/sainv_drop"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%sainv_drop)

dsetname = reals//"/saamg_theta"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%saamg_theta)

dsetname = reals//"/iluc_drop"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%iluc_drop)

dsetname = reals//"/iluc_rate"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%iluc_rate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                             PrecondOptName
!----------------------------------------------------------------------------

! Name of the precondition option, as in the toml file
PURE FUNCTION PrecondOptName(code) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! integer code
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the option

  SELECT CASE (code)
  CASE (TypePrecondOpt%left)
    ans = "LEFT"
  CASE (TypePrecondOpt%right)
    ans = "RIGHT"
  CASE (TypePrecondOpt%both)
    ans = "LEFTRIGHT"
  CASE DEFAULT
    ans = "NONE"
  END SELECT
END FUNCTION PrecondOptName

!----------------------------------------------------------------------------
!                                                                PrecondName
!----------------------------------------------------------------------------

! Name of the preconditioner, as in the toml file
PURE FUNCTION PrecondName(code) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! integer code
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the option

  SELECT CASE (code)
  CASE (TypePrecondOpt%jacobi)
    ans = "JACOBI"
  CASE (TypePrecondOpt%ilu)
    ans = "ILU"
  CASE (TypePrecondOpt%ssor)
    ans = "SSOR"
  CASE (TypePrecondOpt%hybrid)
    ans = "HYBRID"
  CASE (TypePrecondOpt%is)
    ans = "IS"
  CASE (TypePrecondOpt%sainv)
    ans = "SAINV"
  CASE (TypePrecondOpt%saamg)
    ans = "SAAMG"
  CASE (TypePrecondOpt%iluc)
    ans = "ILUC"
  CASE (TypePrecondOpt%adds)
    ans = "ADDS"
  CASE (TypePrecondOpt%ilutp)
    ans = "ILUTP"
  CASE (TypePrecondOpt%ilud)
    ans = "ILUD"
  CASE (TypePrecondOpt%iludp)
    ans = "ILUDP"
  CASE (TypePrecondOpt%ilu0)
    ans = "ILU0"
  CASE (TypePrecondOpt%iluk)
    ans = "ILUK"
  CASE (TypePrecondOpt%ilut)
    ans = "ILUT"
  CASE DEFAULT
    ans = "NONE"
  END SELECT
END FUNCTION PrecondName

!----------------------------------------------------------------------------
!                                                          ConvergenceInName
!----------------------------------------------------------------------------

! Name of the convergence test, as in the toml file
PURE FUNCTION ConvergenceInName(code) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! integer code
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the option

  SELECT CASE (code)
  CASE (TypeConvergenceOpt%sol)
    ans = "SOL"
  CASE (TypeConvergenceOpt%both)
    ans = "RESIDUALSOL"
  CASE DEFAULT
    ans = "RESIDUAL"
  END SELECT
END FUNCTION ConvergenceInName

!----------------------------------------------------------------------------
!                                                        ConvergenceTypeName
!----------------------------------------------------------------------------

! Name of the convergence type, as in the toml file
PURE FUNCTION ConvergenceTypeName(code) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! integer code
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the option

  SELECT CASE (code)
  CASE (TypeConvergenceOpt%absolute)
    ans = "ABSOLUTE"
  CASE DEFAULT
    ans = "RELATIVE"
  END SELECT
END FUNCTION ConvergenceTypeName

!----------------------------------------------------------------------------
!                                                                  ScaleName
!----------------------------------------------------------------------------

! Name of the scaling, as in the toml file
PURE FUNCTION ScaleName(code) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: code
  !! integer code
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the option

  SELECT CASE (code)
  CASE (scale_jacobi)
    ans = "JACOBI"
  CASE (scale_symm_diag)
    ans = "SYMDIAG"
  CASE DEFAULT
    ans = "NONE"
  END SELECT
END FUNCTION ScaleName

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
