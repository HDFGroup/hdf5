!****h* ROBODoc/HDF5
!
! NAME
!  MODULE HDF5
!
! FILE
!  src/fortran/src/HDF5.F90
!
! PURPOSE
!  This is the main module used for linking to the Fortran HDF library.
!
! COPYRIGHT
! * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
!   Copyright by The HDF Group.                                               *
!   All rights reserved.                                                      *
!                                                                             *
!   This file is part of HDF5.  The full HDF5 copyright notice, including     *
!   terms governing use, modification, and redistribution, is contained in    *
!   the LICENSE file, which can be found at the root of the source code       *
!   distribution tree, or in https://www.hdfgroup.org/licenses.               *
!   If you do not have access to either file, you may request a copy from     *
!   help@hdfgroup.org.                                                        *
! * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
!
!*****
MODULE HDF5
  USE H5GLOBAL
  USE H5F
  USE H5G
  USE H5E
  USE H5ES
  USE H5I
  USE H5L
  USE H5S
  USE H5D
  USE H5A
  USE H5T
  USE H5O
  USE H5P
  USE H5R
  USE H5VL
  USE H5FD
  USE H5Z
  USE H5_gen
  USE H5LIB

  ! C interfaces which are also used by H5_gen, so they can't be private to their modules
  PRIVATE :: h5awrite_f_c, h5aread_f_c, h5dwrite_f_c, h5dread_f_c
  PRIVATE :: h5pset_fill_value, h5pget_fill_value, h5pget_c, h5pregister_c, h5pinsert_c
END MODULE HDF5
