// Copyright (c) 2023, 2025, 2026 Nicholas Hayes
// SPDX-License-Identifier: MIT
//
// Altered source: Java decoder adapted from DBPFSharp QfsCompression.cs.
// This port retains scdbpf's nine-byte SC4 framing and caller-owned output API,
// adds bounds and exact output-length checks, and does not include a compressor.
// The exact upstream revision and source checksum are recorded in UPSTREAM.md.
//
// Portions of the original file have been adapted from zlib version 1.2.3.
/*
zlib.h -- interface of the 'zlib' general purpose compression library
version 1.2.3, July 18th, 2005

Copyright (C) 1995-2005 Jean-loup Gailly and Mark Adler

This software is provided 'as-is', without any express or implied
warranty.  In no event will the authors be held liable for any damages
arising from the use of this software.

Permission is granted to anyone to use this software for any purpose,
including commercial applications, and to alter it and redistribute it
freely, subject to the following restrictions:

1. The origin of this software must not be misrepresented; you must not
   claim that you wrote the original software. If you use this software
   in a product, an acknowledgment in the product documentation would be
   appreciated but is not required.
2. Altered source versions must be plainly marked as such, and must not be
   misrepresented as being the original software.
3. This notice may not be removed or altered from any source distribution.

Jean-loup Gailly        Mark Adler
jloup@gzip.org          madler@alumni.caltech.edu
*/
package io.github.memo33.scdbpf;

/** SC4 QFS/RefPack decoder. Framing selection remains owned by DbpfPackager. */
final class QfsDecompression {
    private QfsDecompression() {}

    public static void decompress(byte[] compressedData, byte[] uncompressedData) {
        if (compressedData.length < 9 || uncompressedData.length > 0xFFFFFF) {
            throw malformed("unsupported SC4 buffer size");
        }
        int outputLength = ((compressedData[6] & 0xFF) << 16)
            | ((compressedData[7] & 0xFF) << 8) | (compressedData[8] & 0xFF);
        if ((compressedData[4] & 0xFF) != 0x10 || (compressedData[5] & 0xFF) != 0xFB
                || outputLength != uncompressedData.length) {
            throw malformed("invalid SC4 QFS header or output size");
        }

        int index = 9;
        int outIndex = 0;
        while (index < compressedData.length) {
            int controlByte1 = compressedData[index++] & 0xFF;
            int plainCount;
            int copyCount = 0;
            int copyOffset = 0;

            if (controlByte1 >= 0xFC) {
                plainCount = controlByte1 & 3;
            } else if (controlByte1 >= 0xE0) {
                plainCount = ((controlByte1 & 0x1F) << 2) + 4;
            } else if (controlByte1 >= 0xC0) {
                requireAvailable(compressedData.length, index, 3);
                int controlByte2 = compressedData[index++] & 0xFF;
                int controlByte3 = compressedData[index++] & 0xFF;
                int controlByte4 = compressedData[index++] & 0xFF;
                plainCount = controlByte1 & 3;
                copyCount = ((controlByte1 & 0x0C) << 6) + controlByte4 + 5;
                copyOffset = ((controlByte1 & 0x10) << 12)
                    + (controlByte2 << 8) + controlByte3 + 1;
            } else if (controlByte1 >= 0x80) {
                requireAvailable(compressedData.length, index, 2);
                int controlByte2 = compressedData[index++] & 0xFF;
                int controlByte3 = compressedData[index++] & 0xFF;
                plainCount = (controlByte2 & 0xC0) >> 6;
                copyCount = (controlByte1 & 0x3F) + 4;
                copyOffset = ((controlByte2 & 0x3F) << 8) + controlByte3 + 1;
            } else {
                requireAvailable(compressedData.length, index, 1);
                int controlByte2 = compressedData[index++] & 0xFF;
                plainCount = controlByte1 & 3;
                copyCount = ((controlByte1 & 0x1C) >> 2) + 3;
                copyOffset = ((controlByte1 & 0x60) << 3) + controlByte2 + 1;
            }

            requireAvailable(compressedData.length, index, plainCount);
            requireAvailable(uncompressedData.length, outIndex, plainCount + copyCount);
            if (copyCount != 0 && copyOffset > outIndex + plainCount) {
                throw malformed("copy offset precedes decoded data");
            }
            System.arraycopy(compressedData, index, uncompressedData, outIndex, plainCount);
            index += plainCount;
            outIndex += plainCount;
            // Forward copying deliberately permits references to bytes produced by
            // this same command. System.arraycopy would break overlapping runs.
            int sourceIndex = outIndex - copyOffset;
            for (int i = 0; i < copyCount; i++) {
                uncompressedData[outIndex++] = uncompressedData[sourceIndex++];
            }
            if (controlByte1 >= 0xFC) {
                break;
            }
        }
        // Preserve scdbpf's acceptance of streams ending at exact output length
        // without an EOF opcode, and padding following an explicit EOF opcode.
        if (outIndex != uncompressedData.length) {
            throw malformed("decoded length differs from SC4 QFS header");
        }
    }

    private static void requireAvailable(int length, int position, int count) {
        if (count > length - position) {
            throw malformed("truncated input or output overrun");
        }
    }

    private static IndexOutOfBoundsException malformed(String reason) {
        // DbpfPackager translates this exception into DbpfDecodeFailedException.
        return new IndexOutOfBoundsException(reason);
    }
}
