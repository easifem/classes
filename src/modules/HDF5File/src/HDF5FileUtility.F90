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

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Some additional methods for HDF5File

MODULE HDF5FileUtility
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: CSRSparsity_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: RealVector_
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: ExportDOF
PUBLIC :: ImportDOF
PUBLIC :: ExportCSRSparsity
PUBLIC :: ImportCSRSparsity
PUBLIC :: ExportCSRMatrix
PUBLIC :: ImportCSRMatrix
PUBLIC :: ExportRealVector
PUBLIC :: ImportRealVector
PUBLIC :: ExportIntVector
PUBLIC :: ImportIntVector

PUBLIC :: HDF5ReadScalar
PUBLIC :: HDF5ReadVector
PUBLIC :: HDF5ReadMatrix

PUBLIC :: HDF5GetEntities

PUBLIC :: HDF5WriteVector
PUBLIC :: HDF5WriteMatrix

!----------------------------------------------------------------------------
!                                                            HDF5GetEntities
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the number of entities of a given dimension
!
! Reads the number of mesh entities of dimension `dim` from the group
! `group` of the file `hdf5`.
!
! The routine reads one of the datasets below, chosen by `dim`.
!
! 1. `dim = 0` reads `numPointEntities`.
! 2. `dim = 1` reads `numCurveEntities`.
! 3. `dim = 2` reads `numSurfaceEntities`.
! 4. `dim = 3` reads `numVolumeEntities`.
!
! @note
! In DEBUG mode, the routine raises an error if `dim` is outside 0 to 3.
! It also raises an error if the dataset does not exist.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5GetEntities_test_1.F90)
!
! See also: [[HDF5ReadScalar]]

INTERFACE
  MODULE SUBROUTINE HDF5GetEntities(hdf5, group, dim, tEntities)
    CLASS(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the entity counts
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the entities, 0 to 3
    INTEGER(I4B), INTENT(OUT) :: tEntities
    !! number of entities of dimension `dim`
  END SUBROUTINE HDF5GetEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                                          HDF5ReadIntMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read an integer matrix from the dataset `group/fieldname`
!
! Reads the dataset `group/fieldname` of the file `hdf5` into `VALUE`.
! The routine allocates `VALUE` with the shape of the dataset.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5ReadMatrix_test_1.F90)
!
! See also: [[HDF5ReadRealMatrix]], [[HDF5ReadIntVector]]

INTERFACE HDF5ReadMatrix
  MODULE SUBROUTINE HDF5ReadIntMatrix(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read from the dataset
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadIntMatrix
END INTERFACE HDF5ReadMatrix

!----------------------------------------------------------------------------
!                                                         HDF5ReadRealMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a real matrix from the dataset `group/fieldname`
!
! Reads the dataset `group/fieldname` of the file `hdf5` into `VALUE`.
! The routine allocates `VALUE` with the shape of the dataset.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5ReadMatrix_test_1.F90)
!
! See also: [[HDF5ReadIntMatrix]], [[HDF5ReadRealVector]]

INTERFACE HDF5ReadMatrix
  MODULE SUBROUTINE HDF5ReadRealMatrix(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read from the dataset
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadRealMatrix
END INTERFACE HDF5ReadMatrix

!----------------------------------------------------------------------------
!                                                        HDF5ReadRealVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a real vector from the dataset `group/fieldname`
!
! Reads the dataset `group/fieldname` of the file `hdf5` into `VALUE`.
! The routine allocates `VALUE` with the length of the dataset.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5ReadVector_test_1.F90)
!
! See also: [[HDF5ReadIntVector]], [[HDF5ReadRealMatrix]]

INTERFACE HDF5ReadVector
  MODULE SUBROUTINE HDF5ReadRealVector(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read from the dataset
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadRealVector
END INTERFACE HDF5ReadVector

!----------------------------------------------------------------------------
!                                                         HDF5ReadIntVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read an integer vector from the dataset `group/fieldname`
!
! Reads the dataset `group/fieldname` of the file `hdf5` into `VALUE`.
! The routine allocates `VALUE` with the length of the dataset.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5ReadVector_test_1.F90)
!
! See also: [[HDF5ReadRealVector]], [[HDF5ReadIntMatrix]]

INTERFACE HDF5ReadVector
  MODULE SUBROUTINE HDF5ReadIntVector(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read from the dataset
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadIntVector
END INTERFACE HDF5ReadVector

!----------------------------------------------------------------------------
!                                                            HDF5ReadScalar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a scalar from the dataset `group/fieldname`
!
! Reads the dataset `group/fieldname` of the file `hdf5` into `VALUE`.
! The type of `VALUE` selects what the routine reads. It can be
! `INTEGER(I4B)`, `REAL(DFP)`, `LOGICAL(LGT)`, `String` or `CHARACTER`.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
! It does the same for any other type of `VALUE`.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! @note
! In DEBUG mode, the routine raises an error if the dataset exists and
! the type of `VALUE` is not supported. This error does not depend on
! `check`.
! @endnote
!
! Changes:
!   - 2026-12-15: Raises an error for an unsupported type in DEBUG mode
!   - 2026-12-21: Reads logical values
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5ReadScalar_test_1.F90)
! - [test 2](|classes|HDF5File/examples/HDF5ReadScalar_test_2.F90)
!
! See also: [[HDF5GetEntities]], [[HDF5ReadRealVector]]

INTERFACE
  MODULE SUBROUTINE HDF5ReadScalar(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CLASS(*), INTENT(INOUT) :: VALUE
    !! the value read from the dataset
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadScalar
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 ExportDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a `DOF_` object to the group `group` of an HDF5 file
!
! Writes the components of `obj` into datasets below `group`.
! The routine writes these datasets:
!
! - `group/IntR0/storageFMT`
! - `group/IntR0/mapRow`
! - `group/IntR0/valMapSize`
! - `group/IntR2/map`, only if `obj%map` is allocated
! - `group/IntR1/valMap`, only if `obj%valMap` is allocated
!
! @note
! The file `hdf5` must be open for writing.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportDOF_test_1.F90)
!
! See also: [[ImportDOF]], [[ExportCSRSparsity]]

INTERFACE
  MODULE SUBROUTINE ExportDOF(obj, hdf5, group)
    TYPE(DOF_), INTENT(IN) :: obj
    !! the object to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE ExportDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 ImportDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a `DOF_` object from the group `group` of an HDF5 file
!
! Reads the datasets that [[ExportDOF]] wrote below `group` into `obj`.
! The datasets `storageFMT`, `mapRow` and `valMapSize` must exist.
!
! The datasets `map` and `valMap` are optional. If one is missing, the
! routine leaves the matching component of `obj` unchanged.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportDOF_test_1.F90)
!   exports a `DOF_` object and imports it again
!
! See also: [[ExportDOF]], [[ImportCSRSparsity]]

INTERFACE
  MODULE SUBROUTINE ImportDOF(obj, hdf5, group)
    TYPE(DOF_), INTENT(INOUT) :: obj
    !! the object that receives the data
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the datasets
  END SUBROUTINE ImportDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                         ExportCSRSparsity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a `CSRSparsity_` object to the group `group`
!
! Writes the sparsity pattern `obj` into datasets below `group`.
! The routine writes these datasets:
!
! - `nnz`, `ncol` and `nrow` in `group/IntR0`
! - `isSorted`, `isInitiated`, `isSparsityLock` and `isDiagStored` in
!   `group/BoolR0`
! - `group/IntR1/idiag`, only if `obj%isDiagStored` is `.TRUE.`
! - `group/IntR1/IA`, only if `obj%IA` is allocated
! - `group/IntR1/JA`, only if `obj%JA` is allocated
!
! It writes `idof` and `jdof` with [[ExportDOF]] to the groups
! `group/DofR0/idof` and `group/DofR0/jdof`.
!
! @note
! The routine does not write `row`, which holds the pattern while it is
! being built. Export the pattern after it is locked.
! @endnote
!
! Changes:
!   - 2026-12-15: Writes `isDiagStored` and `idiag`
!   - 2026-12-15: Writes the data below `IntR0`, `IntR1`, `BoolR0` and
!     `DofR0`. They were directly below `group` before.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportCSRSparsity_test_1.F90)
!
! See also: [[ImportCSRSparsity]], [[ExportCSRMatrix]]

INTERFACE
  MODULE SUBROUTINE ExportCSRSparsity(obj, hdf5, group)
    TYPE(CSRSparsity_), INTENT(IN) :: obj
    !! the sparsity pattern to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE ExportCSRSparsity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         ImportCSRSparsity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a `CSRSparsity_` object from the group `group`
!
! Reads the datasets that [[ExportCSRSparsity]] wrote below `group`
! into `obj`. The scalar datasets and the groups `idof` and `jdof`
! must exist. The dataset `isDiagStored` can be missing, as in older
! files.
!
! The datasets `IA` and `JA` are optional. If one is missing, the
! routine leaves the matching component of `obj` unchanged.
!
! If `isDiagStored` is `.TRUE.` in the file, the routine also reads
! `idiag`. Otherwise it sets `obj%isDiagStored` to `.FALSE.` and leaves
! `obj%idiag` unchanged.
!
! @note
! The routine can read older files, which have all data directly below
! `group`, for example `group/nnz`.
! @endnote
!
! Changes:
!   - 2026-12-15: Reads `isDiagStored` and `idiag`
!   - 2026-12-15: Reads the new layout and the older one
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportCSRSparsity_test_1.F90)
!   exports a sparsity pattern and imports it again
! - [test 1](|classes|HDF5File/examples/ImportCSRMatrix_test_1.F90)
!   reads the pattern of a matrix from a file with the older layout
!
! See also: [[ExportCSRSparsity]], [[ImportCSRMatrix]]

INTERFACE
  MODULE SUBROUTINE ImportCSRSparsity(obj, hdf5, group)
    TYPE(CSRSparsity_), INTENT(INOUT) :: obj
    !! the sparsity pattern that receives the data
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the datasets
  END SUBROUTINE ImportCSRSparsity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         ExportCSRMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a `CSRMatrix_` object to the group `group`
!
! Writes the matrix `obj` into datasets below `group`.
! The routine writes these datasets:
!
! - `group/BoolR0/csrOwnership`
! - `group/IntR0/tDimension`
! - `group/StringR0/matrixProp`
! - `group/RealR1/A`, only if `obj%A` is allocated
!
! It writes the sparsity pattern with [[ExportCSRSparsity]] to the group
! `group/CSRSparsityR0/csr`.
!
! Changes:
!   - 2026-12-15: Writes the data below `BoolR0`, `IntR0`, `StringR0`,
!     `RealR1` and `CSRSparsityR0`. They were directly below `group`
!     before.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportCSRMatrix_test_1.F90)
!
! See also: [[ImportCSRMatrix]], [[ExportCSRSparsity]]

INTERFACE
  MODULE SUBROUTINE ExportCSRMatrix(obj, hdf5, group)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the matrix to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE ExportCSRMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                            ImportCSRMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a `CSRMatrix_` object from the group `group`
!
! Reads the datasets that [[ExportCSRMatrix]] wrote below `group`
! into `obj`. The datasets `csrOwnership`, `tDimension` and
! `matrixProp` must exist.
!
! The dataset `A` and the group `csr` are optional. If one is missing,
! the routine leaves the matching component of `obj` unchanged.
! The routine reads `csr` with [[ImportCSRSparsity]].
!
! @note
! The routine can read older files, which have all data directly below
! `group`, for example `group/A`.
! @endnote
!
! Changes:
!   - 2026-12-15: Reads the new layout and the older one
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportCSRMatrix_test_1.F90)
!   exports a matrix and imports it again
! - [test 1](|classes|HDF5File/examples/ImportCSRMatrix_test_1.F90)
!   reads a file with the older layout
!
! See also: [[ExportCSRMatrix]], [[ImportCSRSparsity]]

INTERFACE
  MODULE SUBROUTINE ImportCSRMatrix(obj, hdf5, group)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix that receives the data
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the datasets
  END SUBROUTINE ImportCSRMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                           ExportRealVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a `RealVector_` object to the group `group`
!
! Writes the vector `obj` into two datasets:
!
! - `group/IntR0/tDimension`
! - `group/RealR1/val`
!
! The routine writes the whole of `obj%val`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportRealVector_test_1.F90)
!
! See also: [[ImportRealVector]], [[ExportIntVector]]

INTERFACE
  MODULE SUBROUTINE ExportRealVector(obj, hdf5, group)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the vector to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE ExportRealVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                           ImportRealVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a `RealVector_` object from the group `group`
!
! Reads the datasets `group/IntR0/tDimension` and `group/RealR1/val`
! into `obj`. Both datasets must exist.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportRealVector_test_1.F90)
!   exports a vector and imports it again
!
! See also: [[ExportRealVector]], [[ImportIntVector]]

INTERFACE
  MODULE SUBROUTINE ImportRealVector(obj, hdf5, group)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector that receives the data
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the datasets
  END SUBROUTINE ImportRealVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                           ExportIntVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write an `IntVector_` object to the group `group`
!
! Writes the vector `obj` into two datasets:
!
! - `group/IntR0/tDimension`
! - `group/IntR1/val`, only if `obj%val` is allocated
!
! The routine writes the active part `obj%val(1:obj%tsize)`.
! It does not write the entries after `obj%tsize`.
!
! Changes:
!   - 2026-12-15: Writes only the active part of `val`. The datasets
!     were `group/tDimension` and `group/Val` before.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportIntVector_test_1.F90)
!
! See also: [[ImportIntVector]], [[ExportRealVector]]

INTERFACE
  MODULE SUBROUTINE ExportIntVector(obj, hdf5, group)
    TYPE(IntVector_), INTENT(IN) :: obj
    !! the vector to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the datasets
  END SUBROUTINE ExportIntVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                           ImportIntVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read an `IntVector_` object from the group `group`
!
! Reads the datasets that [[ExportIntVector]] wrote below `group` into
! `obj`. The dataset `group/IntR0/tDimension` must exist.
!
! The routine sets `tsize` and `capacity` of `obj` to the size of the
! dataset `group/IntR1/val`. If this dataset is missing, `obj%val` is not
! allocated on return. Then `tsize` and `capacity` are 0.
!
! @note
! The routine cannot read files with the older datasets
! `group/tDimension` and `group/Val`.
! @endnote
!
! Changes:
!   - 2026-12-15: Sets `tsize` and `capacity`. Reads the new datasets.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ExportIntVector_test_1.F90)
!   exports a vector and imports it again
!
! See also: [[ExportIntVector]], [[ImportRealVector]]

INTERFACE
  MODULE SUBROUTINE ImportIntVector(obj, hdf5, group)
    TYPE(IntVector_), INTENT(INOUT) :: obj
    !! the vector that receives the data
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the datasets
  END SUBROUTINE ImportIntVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                            HDF5WriteVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a character vector to the dataset `group/fieldname`
!
! Writes `VALUE` as a rank-1 string dataset.
! Trailing blanks of each element are removed before writing.
!
! The dataset path is `group` followed by `/` and `fieldname`.
! The routine does not check whether the dataset already exists.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5WriteVector_test_1.F90)
!   writes a vector through the generic interface
!
! See also: [[HDF5ReadCharVector]], [[HDF5WriteCharMatrix]]

INTERFACE HDF5WriteVector
  MODULE SUBROUTINE HDF5WriteCharVector(hdf5, VALUE, group, fieldname)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object, opened for writing
    CHARACTER(*), INTENT(IN) :: VALUE(:)
    !! the vector to write
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
  END SUBROUTINE HDF5WriteCharVector
END INTERFACE HDF5WriteVector

!----------------------------------------------------------------------------
!                                                            HDF5WriteMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a character matrix to the dataset `group/fieldname`
!
! Writes `VALUE` as a rank-2 string dataset.
! Trailing blanks of each element are removed before writing.
!
! The dataset path is `group` followed by `/` and `fieldname`.
! The routine does not check whether the dataset already exists.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5WriteMatrix_test_1.F90)
!   writes a matrix through the generic interface
!
! See also: [[HDF5ReadCharMatrix]], [[HDF5WriteCharVector]]

INTERFACE HDF5WriteMatrix
  MODULE SUBROUTINE HDF5WriteCharMatrix(hdf5, VALUE, group, fieldname)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object, opened for writing
    CHARACTER(*), INTENT(IN) :: VALUE(:, :)
    !! the matrix to write
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
  END SUBROUTINE HDF5WriteCharMatrix
END INTERFACE HDF5WriteMatrix

!----------------------------------------------------------------------------
!                                                            HDF5ReadVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a character vector from the dataset `group/fieldname`
!
! Reads the dataset into `VALUE`.
! The routine first frees `VALUE` and then allocates it with the size of
! the dataset.
!
! The length of the elements is the length of the longest stored string.
! It is at least 1. Shorter strings get trailing blanks.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: Reads whole strings, not only the first character.
!     Uses `check`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5WriteVector_test_1.F90)
!   writes a vector and reads it back
!
! See also: [[HDF5WriteCharVector]], [[HDF5ReadCharMatrix]]

INTERFACE HDF5ReadVector
  MODULE SUBROUTINE HDF5ReadCharVector(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object, opened for reading
    CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector that receives the data
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadCharVector
END INTERFACE HDF5ReadVector

!----------------------------------------------------------------------------
!                                                            HDF5ReadMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a character matrix from the dataset `group/fieldname`
!
! Reads the dataset into `VALUE`.
! The routine first frees `VALUE` and then allocates it with the shape of
! the dataset.
!
! The length of the elements is the length of the longest stored string.
! It is at least 1. Shorter strings get trailing blanks.
!
! If the dataset does not exist, the routine leaves `VALUE` unchanged.
!
! @note
! `check` has an effect in DEBUG mode only. If `check` is `.TRUE.`
! and the dataset does not exist, the routine raises an error.
! @endnote
!
! Changes:
!   - 2026-12-15: Reads whole strings, not only the first character.
!     Uses `check`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/HDF5WriteMatrix_test_1.F90)
!   writes a matrix and reads it back
!
! See also: [[HDF5WriteCharMatrix]], [[HDF5ReadCharVector]]

INTERFACE HDF5ReadMatrix
  MODULE SUBROUTINE HDF5ReadCharMatrix(hdf5, VALUE, group, fieldname, check)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file object, opened for reading
    CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix that receives the data
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the dataset
    CHARACTER(*), INTENT(IN) :: fieldname
    !! name of the dataset
    LOGICAL(LGT), INTENT(IN) :: check
    !! if `.TRUE.`, a missing dataset is an error (DEBUG mode only)
  END SUBROUTINE HDF5ReadCharMatrix
END INTERFACE HDF5ReadMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HDF5FileUtility
