/*
 * Copyright (C) 2014-2025 Jan Marvin Garbuszus and Sebastian Jeworutzki
 *
 * This program is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by the
 * Free Software Foundation; either version 2 of the License, or (at your
 * option) any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
 * more details.
 *
 * You should have received a copy of the GNU General Public License along
 * with this program. If not, see <http://www.gnu.org/licenses/>.
 */

#include "readstata.h"

#include <algorithm>
#include <cstring>
#include <vector>

using namespace Rcpp;
using namespace std;

List read_data(FILE * file,
               const IntegerVector vartype_kk,
               const bool missing, const int8_t release,
               const uint64_t nn, uint32_t kk,
               const IntegerVector vartype_sj,
               const std::string byteorder, const bool swapit) {

  // 1. create the list
  List df(kk);
  for (uint32_t i=0; i<kk; ++i)
  {
    int const type = vartype_kk[i];

    switch(type)
    {
    case STATA_DOUBLE:
    case STATA_FLOAT:
      SET_VECTOR_ELT(df, i, NumericVector(no_init(nn)));
      break;

    case STATA_INT:
    case STATA_SHORTINT:
    case STATA_BYTE:
      SET_VECTOR_ELT(df, i, IntegerVector(no_init(nn)));
      break;

    // return correct column size and create a warning
    case STATA_ALIAS:
      SET_VECTOR_ELT(df, i, CharacterVector(no_init(nn)));
      Rf_warning("File contains unhandled alias variable in column: %d", i + 1);
      break;

    default:
      SET_VECTOR_ELT(df, i, CharacterVector(no_init(nn)));
    break;
    }
  }

  // number of bytes per row, including the skipped variables
  uint32_t const njump = static_cast<uint32_t>(vartype_sj.size());
  std::vector<size_t> width(njump), offset(njump);
  size_t rowlen = 0;
  for (uint32_t i=0; i<njump; ++i)
  {
    int32_t const type = vartype_sj[i];
    switch(type)
    {
    case STATA_DOUBLE:
    case STATA_STRL:
      width[i] = 8;
      break;
    case STATA_FLOAT:
    case STATA_INT:
      width[i] = 4;
      break;
    case STATA_SHORTINT:
      width[i] = 2;
      break;
    case STATA_BYTE:
      width[i] = 1;
      break;
    case STATA_ALIAS:
      width[i] = 0;
      break;
    default:
      // str variables are positive, skipped bytes are negative
      width[i] = static_cast<size_t>(type < 0 ? -type : type);
      break;
    }
    offset[i] = rowlen;
    rowlen += width[i];
  }

  // 2. read blocks of rows and decode them variable by variable
  uint64_t const blocksize = 1 << 20;
  // rows without any bytes (no variables) need only a single block
  uint64_t blockrows = 1;
  if (rowlen == 0)
    blockrows = std::max<uint64_t>(nn, 1);
  else if (rowlen < blocksize)
    blockrows = blocksize / rowlen;
  std::vector<char> block(static_cast<size_t>(blockrows) * rowlen);

  bool const lsf = byteorder.compare("LSF") == 0;

  for (uint64_t first=0; first<nn; first+=blockrows)
  {
    uint64_t const rows = std::min(blockrows, nn - first);
    size_t const nbytes = static_cast<size_t>(rows) * rowlen;
    if (nbytes > 0 && fread(block.data(), nbytes, 1, file) != 1)
      stop("data: unexpected end of file.");

    uint32_t ii = 0;
    for (uint32_t i=0; i<njump; ++i)
    {
      int32_t const type = vartype_sj[i];
      // skipped variables
      if (type <= 0)
        continue;

      SEXP const column = VECTOR_ELT(df, ii);
      ++ii;

      const char * src = block.data() + offset[i];

      switch((type > 0 && type < 2046) ? STATA_STR : type)
      {
      case STATA_DOUBLE:
      {
        double * const out = REAL(column) + first;
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          double val_d = 0;
          std::memcpy(&val_d, src, sizeof(val_d));
          if (swapit)
            val_d = swap_endian(val_d);

          if ((missing == 0) && !(val_d == R_NegInf) && ((val_d<STATA_DOUBLE_NA_MIN) || (val_d>STATA_DOUBLE_NA_MAX)) )
            out[j] = NA_REAL;
          else
            out[j] = val_d;
        }
        break;
      }
      case STATA_FLOAT:
      {
        double * const out = REAL(column) + first;
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          float val_f = 0;
          std::memcpy(&val_f, src, sizeof(val_f));
          if (swapit)
            val_f = swap_endian(val_f);

          double const val_d = static_cast<double>(val_f);
          if ((missing == 0) && ((val_d<STATA_FLOAT_NA_MIN) || (val_d>STATA_FLOAT_NA_MAX)) )
            out[j] = NA_REAL;
          else
            out[j] = val_d;
        }
        break;
      }
        // long
      case STATA_INT:
      {
        int * const out = INTEGER(column) + first;
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          int32_t val_l = 0;
          std::memcpy(&val_l, src, sizeof(val_l));
          if (swapit)
            val_l = swap_endian(val_l);

          if ((missing == 0) && ((val_l<STATA_INT_NA_MIN) || (val_l>STATA_INT_NA_MAX)) )
            out[j] = NA_INTEGER;
          else
            out[j] = val_l;
        }
        break;
      }
        // int
      case STATA_SHORTINT:
      {
        int * const out = INTEGER(column) + first;
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          int16_t val_i = 0;
          std::memcpy(&val_i, src, sizeof(val_i));
          if (swapit)
            val_i = swap_endian(val_i);

          if ((missing == 0) && ((val_i<STATA_SHORTINT_NA_MIN) || (val_i>STATA_SHORTINT_NA_MAX)) )
            out[j] = NA_INTEGER;
          else
            out[j] = val_i;
        }
        break;
      }
        // byte
      case STATA_BYTE:
      {
        int * const out = INTEGER(column) + first;
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          int8_t const val_b = static_cast<int8_t>(*src);

          if (missing == 0 && ( (val_b<STATA_BYTE_NA_MIN) || (val_b>STATA_BYTE_NA_MAX)) )
            out[j] = NA_INTEGER;
          else
            out[j] = val_b;
        }
        break;
      }
        // strings with 2045 or fewer characters
      case STATA_STR:
      {
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          // the string ends at the first binary zero or fills the field
          const void * const end = std::memchr(src, '\0', width[i]);
          int const len = end ? static_cast<int>(static_cast<const char *>(end) - src)
                              : static_cast<int>(width[i]);
          SET_STRING_ELT(column, static_cast<R_xlen_t>(first + j), Rf_mkCharLen(src, len));
        }
        break;
      }
        // string of any length
      case STATA_STRL:
      {// strL 2*4bit or 2 + 6 bit
        for (uint64_t j=0; j<rows; ++j, src+=rowlen)
        {
          uint64_t v = 0, o = 0;

          switch (release)
          {
          case 117:
          {
            uint32_t v32 = 0, o32 = 0;
            std::memcpy(&v32, src, sizeof(v32));
            std::memcpy(&o32, src + sizeof(v32), sizeof(o32));
            if (swapit) {
              v32 = swap_endian(v32);
              o32 = swap_endian(o32);
            }
            v = v32;
            o = o32;
            break;
          }
          case 118:
          case 120:
          {
            uint64_t z = 0;
            std::memcpy(&z, src, sizeof(z));
            if (swapit)
              z = swap_endian(z);

            // 2 byte v and 6 byte o in the byteorder of the file
            v = lsf ? (z & 0xFFFF) : (z >> 48);
            o = lsf ? (z >> 16) : (z & ((static_cast<uint64_t>(1) << 48) - 1));
            break;
          }
          case 119:
          case 121:
          {
            uint64_t z = 0;
            std::memcpy(&z, src, sizeof(z));
            if (swapit)
              z = swap_endian(z);

            // 3 byte v and 5 byte o in the byteorder of the file
            v = lsf ? (z & 0xFFFFFF) : (z >> 40);
            o = lsf ? (z >> 24) : (z & ((static_cast<uint64_t>(1) << 40) - 1));
            break;
          }
          }

          std::string const ref = std::to_string(v) + '_' + std::to_string(o);
          SET_STRING_ELT(column, static_cast<R_xlen_t>(first + j), Rf_mkChar(ref.c_str()));
        }
        break;
      }
      default:
        // alias variables have no data
        break;
      }
    }

    checkUserInterrupt();
  }

  return(df);
}
