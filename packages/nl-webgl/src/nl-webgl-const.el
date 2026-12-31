;;; nl-webgl-const.el --- WebGL 1 constants -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The constants of the WebGL 1 specification, under the names of the
;; specification with the prefix `nl-webgl-'.  The numbers are checked against
;; a browser by tools/webgl-compare.sh.

;;; Code:

(defconst nl-webgl-DEPTH_BUFFER_BIT #x100 "WebGL constant DEPTH_BUFFER_BIT.")
(defconst nl-webgl-STENCIL_BUFFER_BIT #x400 "WebGL constant STENCIL_BUFFER_BIT.")
(defconst nl-webgl-COLOR_BUFFER_BIT #x4000 "WebGL constant COLOR_BUFFER_BIT.")
(defconst nl-webgl-POINTS #x0 "WebGL constant POINTS.")
(defconst nl-webgl-LINES #x1 "WebGL constant LINES.")
(defconst nl-webgl-LINE_LOOP #x2 "WebGL constant LINE_LOOP.")
(defconst nl-webgl-LINE_STRIP #x3 "WebGL constant LINE_STRIP.")
(defconst nl-webgl-TRIANGLES #x4 "WebGL constant TRIANGLES.")
(defconst nl-webgl-TRIANGLE_STRIP #x5 "WebGL constant TRIANGLE_STRIP.")
(defconst nl-webgl-TRIANGLE_FAN #x6 "WebGL constant TRIANGLE_FAN.")
(defconst nl-webgl-ZERO #x0 "WebGL constant ZERO.")
(defconst nl-webgl-ONE #x1 "WebGL constant ONE.")
(defconst nl-webgl-SRC_COLOR #x300 "WebGL constant SRC_COLOR.")
(defconst nl-webgl-ONE_MINUS_SRC_COLOR #x301 "WebGL constant ONE_MINUS_SRC_COLOR.")
(defconst nl-webgl-SRC_ALPHA #x302 "WebGL constant SRC_ALPHA.")
(defconst nl-webgl-ONE_MINUS_SRC_ALPHA #x303 "WebGL constant ONE_MINUS_SRC_ALPHA.")
(defconst nl-webgl-DST_ALPHA #x304 "WebGL constant DST_ALPHA.")
(defconst nl-webgl-ONE_MINUS_DST_ALPHA #x305 "WebGL constant ONE_MINUS_DST_ALPHA.")
(defconst nl-webgl-DST_COLOR #x306 "WebGL constant DST_COLOR.")
(defconst nl-webgl-ONE_MINUS_DST_COLOR #x307 "WebGL constant ONE_MINUS_DST_COLOR.")
(defconst nl-webgl-SRC_ALPHA_SATURATE #x308 "WebGL constant SRC_ALPHA_SATURATE.")
(defconst nl-webgl-CONSTANT_COLOR #x8001 "WebGL constant CONSTANT_COLOR.")
(defconst nl-webgl-ONE_MINUS_CONSTANT_COLOR #x8002 "WebGL constant ONE_MINUS_CONSTANT_COLOR.")
(defconst nl-webgl-CONSTANT_ALPHA #x8003 "WebGL constant CONSTANT_ALPHA.")
(defconst nl-webgl-ONE_MINUS_CONSTANT_ALPHA #x8004 "WebGL constant ONE_MINUS_CONSTANT_ALPHA.")
(defconst nl-webgl-FUNC_ADD #x8006 "WebGL constant FUNC_ADD.")
(defconst nl-webgl-FUNC_SUBTRACT #x800A "WebGL constant FUNC_SUBTRACT.")
(defconst nl-webgl-FUNC_REVERSE_SUBTRACT #x800B "WebGL constant FUNC_REVERSE_SUBTRACT.")
(defconst nl-webgl-BLEND_EQUATION #x8009 "WebGL constant BLEND_EQUATION.")
(defconst nl-webgl-BLEND_EQUATION_RGB #x8009 "WebGL constant BLEND_EQUATION_RGB.")
(defconst nl-webgl-BLEND_EQUATION_ALPHA #x883D "WebGL constant BLEND_EQUATION_ALPHA.")
(defconst nl-webgl-BLEND_DST_RGB #x80C8 "WebGL constant BLEND_DST_RGB.")
(defconst nl-webgl-BLEND_SRC_RGB #x80C9 "WebGL constant BLEND_SRC_RGB.")
(defconst nl-webgl-BLEND_DST_ALPHA #x80CA "WebGL constant BLEND_DST_ALPHA.")
(defconst nl-webgl-BLEND_SRC_ALPHA #x80CB "WebGL constant BLEND_SRC_ALPHA.")
(defconst nl-webgl-BLEND_COLOR #x8005 "WebGL constant BLEND_COLOR.")
(defconst nl-webgl-ARRAY_BUFFER #x8892 "WebGL constant ARRAY_BUFFER.")
(defconst nl-webgl-ELEMENT_ARRAY_BUFFER #x8893 "WebGL constant ELEMENT_ARRAY_BUFFER.")
(defconst nl-webgl-ARRAY_BUFFER_BINDING #x8894 "WebGL constant ARRAY_BUFFER_BINDING.")
(defconst nl-webgl-ELEMENT_ARRAY_BUFFER_BINDING #x8895 "WebGL constant ELEMENT_ARRAY_BUFFER_BINDING.")
(defconst nl-webgl-STREAM_DRAW #x88E0 "WebGL constant STREAM_DRAW.")
(defconst nl-webgl-STATIC_DRAW #x88E4 "WebGL constant STATIC_DRAW.")
(defconst nl-webgl-DYNAMIC_DRAW #x88E8 "WebGL constant DYNAMIC_DRAW.")
(defconst nl-webgl-BUFFER_SIZE #x8764 "WebGL constant BUFFER_SIZE.")
(defconst nl-webgl-BUFFER_USAGE #x8765 "WebGL constant BUFFER_USAGE.")
(defconst nl-webgl-CURRENT_VERTEX_ATTRIB #x8626 "WebGL constant CURRENT_VERTEX_ATTRIB.")
(defconst nl-webgl-FRONT #x404 "WebGL constant FRONT.")
(defconst nl-webgl-BACK #x405 "WebGL constant BACK.")
(defconst nl-webgl-FRONT_AND_BACK #x408 "WebGL constant FRONT_AND_BACK.")
(defconst nl-webgl-CULL_FACE #xB44 "WebGL constant CULL_FACE.")
(defconst nl-webgl-BLEND #xBE2 "WebGL constant BLEND.")
(defconst nl-webgl-DITHER #xBD0 "WebGL constant DITHER.")
(defconst nl-webgl-STENCIL_TEST #xB90 "WebGL constant STENCIL_TEST.")
(defconst nl-webgl-DEPTH_TEST #xB71 "WebGL constant DEPTH_TEST.")
(defconst nl-webgl-SCISSOR_TEST #xC11 "WebGL constant SCISSOR_TEST.")
(defconst nl-webgl-POLYGON_OFFSET_FILL #x8037 "WebGL constant POLYGON_OFFSET_FILL.")
(defconst nl-webgl-SAMPLE_ALPHA_TO_COVERAGE #x809E "WebGL constant SAMPLE_ALPHA_TO_COVERAGE.")
(defconst nl-webgl-SAMPLE_COVERAGE #x80A0 "WebGL constant SAMPLE_COVERAGE.")
(defconst nl-webgl-NO_ERROR #x0 "WebGL constant NO_ERROR.")
(defconst nl-webgl-INVALID_ENUM #x500 "WebGL constant INVALID_ENUM.")
(defconst nl-webgl-INVALID_VALUE #x501 "WebGL constant INVALID_VALUE.")
(defconst nl-webgl-INVALID_OPERATION #x502 "WebGL constant INVALID_OPERATION.")
(defconst nl-webgl-OUT_OF_MEMORY #x505 "WebGL constant OUT_OF_MEMORY.")
(defconst nl-webgl-INVALID_FRAMEBUFFER_OPERATION #x506 "WebGL constant INVALID_FRAMEBUFFER_OPERATION.")
(defconst nl-webgl-CONTEXT_LOST_WEBGL #x9242 "WebGL constant CONTEXT_LOST_WEBGL.")
(defconst nl-webgl-CW #x900 "WebGL constant CW.")
(defconst nl-webgl-CCW #x901 "WebGL constant CCW.")
(defconst nl-webgl-LINE_WIDTH #xB21 "WebGL constant LINE_WIDTH.")
(defconst nl-webgl-ALIASED_POINT_SIZE_RANGE #x846D "WebGL constant ALIASED_POINT_SIZE_RANGE.")
(defconst nl-webgl-ALIASED_LINE_WIDTH_RANGE #x846E "WebGL constant ALIASED_LINE_WIDTH_RANGE.")
(defconst nl-webgl-CULL_FACE_MODE #xB45 "WebGL constant CULL_FACE_MODE.")
(defconst nl-webgl-FRONT_FACE #xB46 "WebGL constant FRONT_FACE.")
(defconst nl-webgl-DEPTH_RANGE #xB70 "WebGL constant DEPTH_RANGE.")
(defconst nl-webgl-DEPTH_WRITEMASK #xB72 "WebGL constant DEPTH_WRITEMASK.")
(defconst nl-webgl-DEPTH_CLEAR_VALUE #xB73 "WebGL constant DEPTH_CLEAR_VALUE.")
(defconst nl-webgl-DEPTH_FUNC #xB74 "WebGL constant DEPTH_FUNC.")
(defconst nl-webgl-STENCIL_CLEAR_VALUE #xB91 "WebGL constant STENCIL_CLEAR_VALUE.")
(defconst nl-webgl-STENCIL_FUNC #xB92 "WebGL constant STENCIL_FUNC.")
(defconst nl-webgl-STENCIL_FAIL #xB94 "WebGL constant STENCIL_FAIL.")
(defconst nl-webgl-STENCIL_PASS_DEPTH_FAIL #xB95 "WebGL constant STENCIL_PASS_DEPTH_FAIL.")
(defconst nl-webgl-STENCIL_PASS_DEPTH_PASS #xB96 "WebGL constant STENCIL_PASS_DEPTH_PASS.")
(defconst nl-webgl-STENCIL_REF #xB97 "WebGL constant STENCIL_REF.")
(defconst nl-webgl-STENCIL_VALUE_MASK #xB93 "WebGL constant STENCIL_VALUE_MASK.")
(defconst nl-webgl-STENCIL_WRITEMASK #xB98 "WebGL constant STENCIL_WRITEMASK.")
(defconst nl-webgl-STENCIL_BACK_FUNC #x8800 "WebGL constant STENCIL_BACK_FUNC.")
(defconst nl-webgl-STENCIL_BACK_FAIL #x8801 "WebGL constant STENCIL_BACK_FAIL.")
(defconst nl-webgl-STENCIL_BACK_PASS_DEPTH_FAIL #x8802 "WebGL constant STENCIL_BACK_PASS_DEPTH_FAIL.")
(defconst nl-webgl-STENCIL_BACK_PASS_DEPTH_PASS #x8803 "WebGL constant STENCIL_BACK_PASS_DEPTH_PASS.")
(defconst nl-webgl-STENCIL_BACK_REF #x8CA3 "WebGL constant STENCIL_BACK_REF.")
(defconst nl-webgl-STENCIL_BACK_VALUE_MASK #x8CA4 "WebGL constant STENCIL_BACK_VALUE_MASK.")
(defconst nl-webgl-STENCIL_BACK_WRITEMASK #x8CA5 "WebGL constant STENCIL_BACK_WRITEMASK.")
(defconst nl-webgl-VIEWPORT #xBA2 "WebGL constant VIEWPORT.")
(defconst nl-webgl-SCISSOR_BOX #xC10 "WebGL constant SCISSOR_BOX.")
(defconst nl-webgl-COLOR_CLEAR_VALUE #xC22 "WebGL constant COLOR_CLEAR_VALUE.")
(defconst nl-webgl-COLOR_WRITEMASK #xC23 "WebGL constant COLOR_WRITEMASK.")
(defconst nl-webgl-UNPACK_ALIGNMENT #xCF5 "WebGL constant UNPACK_ALIGNMENT.")
(defconst nl-webgl-PACK_ALIGNMENT #xD05 "WebGL constant PACK_ALIGNMENT.")
(defconst nl-webgl-MAX_TEXTURE_SIZE #xD33 "WebGL constant MAX_TEXTURE_SIZE.")
(defconst nl-webgl-MAX_VIEWPORT_DIMS #xD3A "WebGL constant MAX_VIEWPORT_DIMS.")
(defconst nl-webgl-SUBPIXEL_BITS #xD50 "WebGL constant SUBPIXEL_BITS.")
(defconst nl-webgl-RED_BITS #xD52 "WebGL constant RED_BITS.")
(defconst nl-webgl-GREEN_BITS #xD53 "WebGL constant GREEN_BITS.")
(defconst nl-webgl-BLUE_BITS #xD54 "WebGL constant BLUE_BITS.")
(defconst nl-webgl-ALPHA_BITS #xD55 "WebGL constant ALPHA_BITS.")
(defconst nl-webgl-DEPTH_BITS #xD56 "WebGL constant DEPTH_BITS.")
(defconst nl-webgl-STENCIL_BITS #xD57 "WebGL constant STENCIL_BITS.")
(defconst nl-webgl-POLYGON_OFFSET_UNITS #x2A00 "WebGL constant POLYGON_OFFSET_UNITS.")
(defconst nl-webgl-POLYGON_OFFSET_FACTOR #x8038 "WebGL constant POLYGON_OFFSET_FACTOR.")
(defconst nl-webgl-TEXTURE_BINDING_2D #x8069 "WebGL constant TEXTURE_BINDING_2D.")
(defconst nl-webgl-SAMPLE_BUFFERS #x80A8 "WebGL constant SAMPLE_BUFFERS.")
(defconst nl-webgl-SAMPLES #x80A9 "WebGL constant SAMPLES.")
(defconst nl-webgl-SAMPLE_COVERAGE_VALUE #x80AA "WebGL constant SAMPLE_COVERAGE_VALUE.")
(defconst nl-webgl-SAMPLE_COVERAGE_INVERT #x80AB "WebGL constant SAMPLE_COVERAGE_INVERT.")
(defconst nl-webgl-COMPRESSED_TEXTURE_FORMATS #x86A3 "WebGL constant COMPRESSED_TEXTURE_FORMATS.")
(defconst nl-webgl-DONT_CARE #x1100 "WebGL constant DONT_CARE.")
(defconst nl-webgl-FASTEST #x1101 "WebGL constant FASTEST.")
(defconst nl-webgl-NICEST #x1102 "WebGL constant NICEST.")
(defconst nl-webgl-GENERATE_MIPMAP_HINT #x8192 "WebGL constant GENERATE_MIPMAP_HINT.")
(defconst nl-webgl-BYTE #x1400 "WebGL constant BYTE.")
(defconst nl-webgl-UNSIGNED_BYTE #x1401 "WebGL constant UNSIGNED_BYTE.")
(defconst nl-webgl-SHORT #x1402 "WebGL constant SHORT.")
(defconst nl-webgl-UNSIGNED_SHORT #x1403 "WebGL constant UNSIGNED_SHORT.")
(defconst nl-webgl-INT #x1404 "WebGL constant INT.")
(defconst nl-webgl-UNSIGNED_INT #x1405 "WebGL constant UNSIGNED_INT.")
(defconst nl-webgl-FLOAT #x1406 "WebGL constant FLOAT.")
(defconst nl-webgl-DEPTH_COMPONENT #x1902 "WebGL constant DEPTH_COMPONENT.")
(defconst nl-webgl-ALPHA #x1906 "WebGL constant ALPHA.")
(defconst nl-webgl-RGB #x1907 "WebGL constant RGB.")
(defconst nl-webgl-RGBA #x1908 "WebGL constant RGBA.")
(defconst nl-webgl-LUMINANCE #x1909 "WebGL constant LUMINANCE.")
(defconst nl-webgl-LUMINANCE_ALPHA #x190A "WebGL constant LUMINANCE_ALPHA.")
(defconst nl-webgl-UNSIGNED_SHORT_4_4_4_4 #x8033 "WebGL constant UNSIGNED_SHORT_4_4_4_4.")
(defconst nl-webgl-UNSIGNED_SHORT_5_5_5_1 #x8034 "WebGL constant UNSIGNED_SHORT_5_5_5_1.")
(defconst nl-webgl-UNSIGNED_SHORT_5_6_5 #x8363 "WebGL constant UNSIGNED_SHORT_5_6_5.")
(defconst nl-webgl-MAX_VERTEX_ATTRIBS #x8869 "WebGL constant MAX_VERTEX_ATTRIBS.")
(defconst nl-webgl-MAX_VERTEX_UNIFORM_VECTORS #x8DFB "WebGL constant MAX_VERTEX_UNIFORM_VECTORS.")
(defconst nl-webgl-MAX_VARYING_VECTORS #x8DFC "WebGL constant MAX_VARYING_VECTORS.")
(defconst nl-webgl-MAX_COMBINED_TEXTURE_IMAGE_UNITS #x8B4D "WebGL constant MAX_COMBINED_TEXTURE_IMAGE_UNITS.")
(defconst nl-webgl-MAX_VERTEX_TEXTURE_IMAGE_UNITS #x8B4C "WebGL constant MAX_VERTEX_TEXTURE_IMAGE_UNITS.")
(defconst nl-webgl-MAX_TEXTURE_IMAGE_UNITS #x8872 "WebGL constant MAX_TEXTURE_IMAGE_UNITS.")
(defconst nl-webgl-MAX_FRAGMENT_UNIFORM_VECTORS #x8DFD "WebGL constant MAX_FRAGMENT_UNIFORM_VECTORS.")
(defconst nl-webgl-DELETE_STATUS #x8B80 "WebGL constant DELETE_STATUS.")
(defconst nl-webgl-LINK_STATUS #x8B82 "WebGL constant LINK_STATUS.")
(defconst nl-webgl-VALIDATE_STATUS #x8B83 "WebGL constant VALIDATE_STATUS.")
(defconst nl-webgl-ATTACHED_SHADERS #x8B85 "WebGL constant ATTACHED_SHADERS.")
(defconst nl-webgl-ACTIVE_UNIFORMS #x8B86 "WebGL constant ACTIVE_UNIFORMS.")
(defconst nl-webgl-ACTIVE_ATTRIBUTES #x8B89 "WebGL constant ACTIVE_ATTRIBUTES.")
(defconst nl-webgl-SHADING_LANGUAGE_VERSION #x8B8C "WebGL constant SHADING_LANGUAGE_VERSION.")
(defconst nl-webgl-CURRENT_PROGRAM #x8B8D "WebGL constant CURRENT_PROGRAM.")
(defconst nl-webgl-NEVER #x200 "WebGL constant NEVER.")
(defconst nl-webgl-LESS #x201 "WebGL constant LESS.")
(defconst nl-webgl-EQUAL #x202 "WebGL constant EQUAL.")
(defconst nl-webgl-LEQUAL #x203 "WebGL constant LEQUAL.")
(defconst nl-webgl-GREATER #x204 "WebGL constant GREATER.")
(defconst nl-webgl-NOTEQUAL #x205 "WebGL constant NOTEQUAL.")
(defconst nl-webgl-GEQUAL #x206 "WebGL constant GEQUAL.")
(defconst nl-webgl-ALWAYS #x207 "WebGL constant ALWAYS.")
(defconst nl-webgl-KEEP #x1E00 "WebGL constant KEEP.")
(defconst nl-webgl-REPLACE #x1E01 "WebGL constant REPLACE.")
(defconst nl-webgl-INCR #x1E02 "WebGL constant INCR.")
(defconst nl-webgl-DECR #x1E03 "WebGL constant DECR.")
(defconst nl-webgl-INVERT #x150A "WebGL constant INVERT.")
(defconst nl-webgl-INCR_WRAP #x8507 "WebGL constant INCR_WRAP.")
(defconst nl-webgl-DECR_WRAP #x8508 "WebGL constant DECR_WRAP.")
(defconst nl-webgl-VENDOR #x1F00 "WebGL constant VENDOR.")
(defconst nl-webgl-RENDERER #x1F01 "WebGL constant RENDERER.")
(defconst nl-webgl-VERSION #x1F02 "WebGL constant VERSION.")
(defconst nl-webgl-NEAREST #x2600 "WebGL constant NEAREST.")
(defconst nl-webgl-LINEAR #x2601 "WebGL constant LINEAR.")
(defconst nl-webgl-NEAREST_MIPMAP_NEAREST #x2700 "WebGL constant NEAREST_MIPMAP_NEAREST.")
(defconst nl-webgl-LINEAR_MIPMAP_NEAREST #x2701 "WebGL constant LINEAR_MIPMAP_NEAREST.")
(defconst nl-webgl-NEAREST_MIPMAP_LINEAR #x2702 "WebGL constant NEAREST_MIPMAP_LINEAR.")
(defconst nl-webgl-LINEAR_MIPMAP_LINEAR #x2703 "WebGL constant LINEAR_MIPMAP_LINEAR.")
(defconst nl-webgl-TEXTURE_MAG_FILTER #x2800 "WebGL constant TEXTURE_MAG_FILTER.")
(defconst nl-webgl-TEXTURE_MIN_FILTER #x2801 "WebGL constant TEXTURE_MIN_FILTER.")
(defconst nl-webgl-TEXTURE_WRAP_S #x2802 "WebGL constant TEXTURE_WRAP_S.")
(defconst nl-webgl-TEXTURE_WRAP_T #x2803 "WebGL constant TEXTURE_WRAP_T.")
(defconst nl-webgl-TEXTURE_2D #xDE1 "WebGL constant TEXTURE_2D.")
(defconst nl-webgl-TEXTURE #x1702 "WebGL constant TEXTURE.")
(defconst nl-webgl-TEXTURE_CUBE_MAP #x8513 "WebGL constant TEXTURE_CUBE_MAP.")
(defconst nl-webgl-TEXTURE_BINDING_CUBE_MAP #x8514 "WebGL constant TEXTURE_BINDING_CUBE_MAP.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X #x8515 "WebGL constant TEXTURE_CUBE_MAP_POSITIVE_X.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_X #x8516 "WebGL constant TEXTURE_CUBE_MAP_NEGATIVE_X.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_Y #x8517 "WebGL constant TEXTURE_CUBE_MAP_POSITIVE_Y.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Y #x8518 "WebGL constant TEXTURE_CUBE_MAP_NEGATIVE_Y.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_Z #x8519 "WebGL constant TEXTURE_CUBE_MAP_POSITIVE_Z.")
(defconst nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Z #x851A "WebGL constant TEXTURE_CUBE_MAP_NEGATIVE_Z.")
(defconst nl-webgl-MAX_CUBE_MAP_TEXTURE_SIZE #x851C "WebGL constant MAX_CUBE_MAP_TEXTURE_SIZE.")
(defconst nl-webgl-TEXTURE0 #x84C0 "WebGL constant TEXTURE0.")
(defconst nl-webgl-ACTIVE_TEXTURE #x84E0 "WebGL constant ACTIVE_TEXTURE.")
(defconst nl-webgl-REPEAT #x2901 "WebGL constant REPEAT.")
(defconst nl-webgl-CLAMP_TO_EDGE #x812F "WebGL constant CLAMP_TO_EDGE.")
(defconst nl-webgl-MIRRORED_REPEAT #x8370 "WebGL constant MIRRORED_REPEAT.")
(defconst nl-webgl-FLOAT_VEC2 #x8B50 "WebGL constant FLOAT_VEC2.")
(defconst nl-webgl-FLOAT_VEC3 #x8B51 "WebGL constant FLOAT_VEC3.")
(defconst nl-webgl-FLOAT_VEC4 #x8B52 "WebGL constant FLOAT_VEC4.")
(defconst nl-webgl-INT_VEC2 #x8B53 "WebGL constant INT_VEC2.")
(defconst nl-webgl-INT_VEC3 #x8B54 "WebGL constant INT_VEC3.")
(defconst nl-webgl-INT_VEC4 #x8B55 "WebGL constant INT_VEC4.")
(defconst nl-webgl-BOOL #x8B56 "WebGL constant BOOL.")
(defconst nl-webgl-BOOL_VEC2 #x8B57 "WebGL constant BOOL_VEC2.")
(defconst nl-webgl-BOOL_VEC3 #x8B58 "WebGL constant BOOL_VEC3.")
(defconst nl-webgl-BOOL_VEC4 #x8B59 "WebGL constant BOOL_VEC4.")
(defconst nl-webgl-FLOAT_MAT2 #x8B5A "WebGL constant FLOAT_MAT2.")
(defconst nl-webgl-FLOAT_MAT3 #x8B5B "WebGL constant FLOAT_MAT3.")
(defconst nl-webgl-FLOAT_MAT4 #x8B5C "WebGL constant FLOAT_MAT4.")
(defconst nl-webgl-SAMPLER_2D #x8B5E "WebGL constant SAMPLER_2D.")
(defconst nl-webgl-SAMPLER_CUBE #x8B60 "WebGL constant SAMPLER_CUBE.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_ENABLED #x8622 "WebGL constant VERTEX_ATTRIB_ARRAY_ENABLED.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_SIZE #x8623 "WebGL constant VERTEX_ATTRIB_ARRAY_SIZE.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_STRIDE #x8624 "WebGL constant VERTEX_ATTRIB_ARRAY_STRIDE.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_TYPE #x8625 "WebGL constant VERTEX_ATTRIB_ARRAY_TYPE.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_NORMALIZED #x886A "WebGL constant VERTEX_ATTRIB_ARRAY_NORMALIZED.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_POINTER #x8645 "WebGL constant VERTEX_ATTRIB_ARRAY_POINTER.")
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_BUFFER_BINDING #x889F "WebGL constant VERTEX_ATTRIB_ARRAY_BUFFER_BINDING.")
(defconst nl-webgl-IMPLEMENTATION_COLOR_READ_TYPE #x8B9A "WebGL constant IMPLEMENTATION_COLOR_READ_TYPE.")
(defconst nl-webgl-IMPLEMENTATION_COLOR_READ_FORMAT #x8B9B "WebGL constant IMPLEMENTATION_COLOR_READ_FORMAT.")
(defconst nl-webgl-FRAMEBUFFER #x8D40 "WebGL constant FRAMEBUFFER.")
(defconst nl-webgl-RENDERBUFFER #x8D41 "WebGL constant RENDERBUFFER.")
(defconst nl-webgl-RGBA4 #x8056 "WebGL constant RGBA4.")
(defconst nl-webgl-RGB5_A1 #x8057 "WebGL constant RGB5_A1.")
(defconst nl-webgl-RGB565 #x8D62 "WebGL constant RGB565.")
(defconst nl-webgl-DEPTH_COMPONENT16 #x81A5 "WebGL constant DEPTH_COMPONENT16.")
(defconst nl-webgl-STENCIL_INDEX8 #x8D48 "WebGL constant STENCIL_INDEX8.")
(defconst nl-webgl-DEPTH_STENCIL #x84F9 "WebGL constant DEPTH_STENCIL.")
(defconst nl-webgl-RENDERBUFFER_WIDTH #x8D42 "WebGL constant RENDERBUFFER_WIDTH.")
(defconst nl-webgl-RENDERBUFFER_HEIGHT #x8D43 "WebGL constant RENDERBUFFER_HEIGHT.")
(defconst nl-webgl-RENDERBUFFER_INTERNAL_FORMAT #x8D44 "WebGL constant RENDERBUFFER_INTERNAL_FORMAT.")
(defconst nl-webgl-RENDERBUFFER_RED_SIZE #x8D50 "WebGL constant RENDERBUFFER_RED_SIZE.")
(defconst nl-webgl-RENDERBUFFER_GREEN_SIZE #x8D51 "WebGL constant RENDERBUFFER_GREEN_SIZE.")
(defconst nl-webgl-RENDERBUFFER_BLUE_SIZE #x8D52 "WebGL constant RENDERBUFFER_BLUE_SIZE.")
(defconst nl-webgl-RENDERBUFFER_ALPHA_SIZE #x8D53 "WebGL constant RENDERBUFFER_ALPHA_SIZE.")
(defconst nl-webgl-RENDERBUFFER_DEPTH_SIZE #x8D54 "WebGL constant RENDERBUFFER_DEPTH_SIZE.")
(defconst nl-webgl-RENDERBUFFER_STENCIL_SIZE #x8D55 "WebGL constant RENDERBUFFER_STENCIL_SIZE.")
(defconst nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE #x8CD0 "WebGL constant FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE.")
(defconst nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_NAME #x8CD1 "WebGL constant FRAMEBUFFER_ATTACHMENT_OBJECT_NAME.")
(defconst nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_LEVEL #x8CD2 "WebGL constant FRAMEBUFFER_ATTACHMENT_TEXTURE_LEVEL.")
(defconst nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_CUBE_MAP_FACE #x8CD3 "WebGL constant FRAMEBUFFER_ATTACHMENT_TEXTURE_CUBE_MAP_FACE.")
(defconst nl-webgl-COLOR_ATTACHMENT0 #x8CE0 "WebGL constant COLOR_ATTACHMENT0.")
(defconst nl-webgl-DEPTH_ATTACHMENT #x8D00 "WebGL constant DEPTH_ATTACHMENT.")
(defconst nl-webgl-STENCIL_ATTACHMENT #x8D20 "WebGL constant STENCIL_ATTACHMENT.")
(defconst nl-webgl-DEPTH_STENCIL_ATTACHMENT #x821A "WebGL constant DEPTH_STENCIL_ATTACHMENT.")
(defconst nl-webgl-NONE #x0 "WebGL constant NONE.")
(defconst nl-webgl-FRAMEBUFFER_COMPLETE #x8CD5 "WebGL constant FRAMEBUFFER_COMPLETE.")
(defconst nl-webgl-FRAMEBUFFER_INCOMPLETE_ATTACHMENT #x8CD6 "WebGL constant FRAMEBUFFER_INCOMPLETE_ATTACHMENT.")
(defconst nl-webgl-FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT #x8CD7 "WebGL constant FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT.")
(defconst nl-webgl-FRAMEBUFFER_INCOMPLETE_DIMENSIONS #x8CD9 "WebGL constant FRAMEBUFFER_INCOMPLETE_DIMENSIONS.")
(defconst nl-webgl-FRAMEBUFFER_UNSUPPORTED #x8CDD "WebGL constant FRAMEBUFFER_UNSUPPORTED.")
(defconst nl-webgl-FRAMEBUFFER_BINDING #x8CA6 "WebGL constant FRAMEBUFFER_BINDING.")
(defconst nl-webgl-RENDERBUFFER_BINDING #x8CA7 "WebGL constant RENDERBUFFER_BINDING.")
(defconst nl-webgl-MAX_RENDERBUFFER_SIZE #x84E8 "WebGL constant MAX_RENDERBUFFER_SIZE.")
(defconst nl-webgl-UNPACK_FLIP_Y_WEBGL #x9240 "WebGL constant UNPACK_FLIP_Y_WEBGL.")
(defconst nl-webgl-UNPACK_PREMULTIPLY_ALPHA_WEBGL #x9241 "WebGL constant UNPACK_PREMULTIPLY_ALPHA_WEBGL.")
(defconst nl-webgl-UNPACK_COLORSPACE_CONVERSION_WEBGL #x9243 "WebGL constant UNPACK_COLORSPACE_CONVERSION_WEBGL.")
(defconst nl-webgl-BROWSER_DEFAULT_WEBGL #x9244 "WebGL constant BROWSER_DEFAULT_WEBGL.")
(defconst nl-webgl-FRAGMENT_SHADER #x8B30 "WebGL constant FRAGMENT_SHADER.")
(defconst nl-webgl-VERTEX_SHADER #x8B31 "WebGL constant VERTEX_SHADER.")
(defconst nl-webgl-SHADER_TYPE #x8B4F "WebGL constant SHADER_TYPE.")
(defconst nl-webgl-TEXTURE1 #x84C1 "WebGL constant TEXTURE1.")
(defconst nl-webgl-TEXTURE2 #x84C2 "WebGL constant TEXTURE2.")
(defconst nl-webgl-TEXTURE3 #x84C3 "WebGL constant TEXTURE3.")
(defconst nl-webgl-TEXTURE4 #x84C4 "WebGL constant TEXTURE4.")
(defconst nl-webgl-TEXTURE5 #x84C5 "WebGL constant TEXTURE5.")
(defconst nl-webgl-TEXTURE6 #x84C6 "WebGL constant TEXTURE6.")
(defconst nl-webgl-TEXTURE7 #x84C7 "WebGL constant TEXTURE7.")
(defconst nl-webgl-TEXTURE8 #x84C8 "WebGL constant TEXTURE8.")
(defconst nl-webgl-TEXTURE9 #x84C9 "WebGL constant TEXTURE9.")
(defconst nl-webgl-TEXTURE10 #x84CA "WebGL constant TEXTURE10.")
(defconst nl-webgl-TEXTURE11 #x84CB "WebGL constant TEXTURE11.")
(defconst nl-webgl-TEXTURE12 #x84CC "WebGL constant TEXTURE12.")
(defconst nl-webgl-TEXTURE13 #x84CD "WebGL constant TEXTURE13.")
(defconst nl-webgl-TEXTURE14 #x84CE "WebGL constant TEXTURE14.")
(defconst nl-webgl-TEXTURE15 #x84CF "WebGL constant TEXTURE15.")
(defconst nl-webgl-TEXTURE16 #x84D0 "WebGL constant TEXTURE16.")
(defconst nl-webgl-TEXTURE17 #x84D1 "WebGL constant TEXTURE17.")
(defconst nl-webgl-TEXTURE18 #x84D2 "WebGL constant TEXTURE18.")
(defconst nl-webgl-TEXTURE19 #x84D3 "WebGL constant TEXTURE19.")
(defconst nl-webgl-TEXTURE20 #x84D4 "WebGL constant TEXTURE20.")
(defconst nl-webgl-TEXTURE21 #x84D5 "WebGL constant TEXTURE21.")
(defconst nl-webgl-TEXTURE22 #x84D6 "WebGL constant TEXTURE22.")
(defconst nl-webgl-TEXTURE23 #x84D7 "WebGL constant TEXTURE23.")
(defconst nl-webgl-TEXTURE24 #x84D8 "WebGL constant TEXTURE24.")
(defconst nl-webgl-TEXTURE25 #x84D9 "WebGL constant TEXTURE25.")
(defconst nl-webgl-TEXTURE26 #x84DA "WebGL constant TEXTURE26.")
(defconst nl-webgl-TEXTURE27 #x84DB "WebGL constant TEXTURE27.")
(defconst nl-webgl-TEXTURE28 #x84DC "WebGL constant TEXTURE28.")
(defconst nl-webgl-TEXTURE29 #x84DD "WebGL constant TEXTURE29.")
(defconst nl-webgl-TEXTURE30 #x84DE "WebGL constant TEXTURE30.")
(defconst nl-webgl-TEXTURE31 #x84DF "WebGL constant TEXTURE31.")
(defconst nl-webgl-COMPILE_STATUS #x8B81 "WebGL constant COMPILE_STATUS.")
(defconst nl-webgl-LOW_FLOAT #x8DF0 "WebGL constant LOW_FLOAT.")
(defconst nl-webgl-MEDIUM_FLOAT #x8DF1 "WebGL constant MEDIUM_FLOAT.")
(defconst nl-webgl-HIGH_FLOAT #x8DF2 "WebGL constant HIGH_FLOAT.")
(defconst nl-webgl-LOW_INT #x8DF3 "WebGL constant LOW_INT.")
(defconst nl-webgl-MEDIUM_INT #x8DF4 "WebGL constant MEDIUM_INT.")
(defconst nl-webgl-HIGH_INT #x8DF5 "WebGL constant HIGH_INT.")
(defconst nl-webgl-RGB8 #x8051 "WebGL constant RGB8.")
(defconst nl-webgl-RGBA8 #x8058 "WebGL constant RGBA8.")

(defconst nl-webgl--constant-names
  '(DEPTH_BUFFER_BIT STENCIL_BUFFER_BIT COLOR_BUFFER_BIT POINTS
    LINES LINE_LOOP LINE_STRIP TRIANGLES
    TRIANGLE_STRIP TRIANGLE_FAN ZERO ONE
    SRC_COLOR ONE_MINUS_SRC_COLOR SRC_ALPHA ONE_MINUS_SRC_ALPHA
    DST_ALPHA ONE_MINUS_DST_ALPHA DST_COLOR ONE_MINUS_DST_COLOR
    SRC_ALPHA_SATURATE CONSTANT_COLOR ONE_MINUS_CONSTANT_COLOR CONSTANT_ALPHA
    ONE_MINUS_CONSTANT_ALPHA FUNC_ADD FUNC_SUBTRACT FUNC_REVERSE_SUBTRACT
    BLEND_EQUATION BLEND_EQUATION_RGB BLEND_EQUATION_ALPHA BLEND_DST_RGB
    BLEND_SRC_RGB BLEND_DST_ALPHA BLEND_SRC_ALPHA BLEND_COLOR
    ARRAY_BUFFER ELEMENT_ARRAY_BUFFER ARRAY_BUFFER_BINDING ELEMENT_ARRAY_BUFFER_BINDING
    STREAM_DRAW STATIC_DRAW DYNAMIC_DRAW BUFFER_SIZE
    BUFFER_USAGE CURRENT_VERTEX_ATTRIB FRONT BACK
    FRONT_AND_BACK CULL_FACE BLEND DITHER
    STENCIL_TEST DEPTH_TEST SCISSOR_TEST POLYGON_OFFSET_FILL
    SAMPLE_ALPHA_TO_COVERAGE SAMPLE_COVERAGE NO_ERROR INVALID_ENUM
    INVALID_VALUE INVALID_OPERATION OUT_OF_MEMORY INVALID_FRAMEBUFFER_OPERATION
    CONTEXT_LOST_WEBGL CW CCW LINE_WIDTH
    ALIASED_POINT_SIZE_RANGE ALIASED_LINE_WIDTH_RANGE CULL_FACE_MODE FRONT_FACE
    DEPTH_RANGE DEPTH_WRITEMASK DEPTH_CLEAR_VALUE DEPTH_FUNC
    STENCIL_CLEAR_VALUE STENCIL_FUNC STENCIL_FAIL STENCIL_PASS_DEPTH_FAIL
    STENCIL_PASS_DEPTH_PASS STENCIL_REF STENCIL_VALUE_MASK STENCIL_WRITEMASK
    STENCIL_BACK_FUNC STENCIL_BACK_FAIL STENCIL_BACK_PASS_DEPTH_FAIL STENCIL_BACK_PASS_DEPTH_PASS
    STENCIL_BACK_REF STENCIL_BACK_VALUE_MASK STENCIL_BACK_WRITEMASK VIEWPORT
    SCISSOR_BOX COLOR_CLEAR_VALUE COLOR_WRITEMASK UNPACK_ALIGNMENT
    PACK_ALIGNMENT MAX_TEXTURE_SIZE MAX_VIEWPORT_DIMS SUBPIXEL_BITS
    RED_BITS GREEN_BITS BLUE_BITS ALPHA_BITS
    DEPTH_BITS STENCIL_BITS POLYGON_OFFSET_UNITS POLYGON_OFFSET_FACTOR
    TEXTURE_BINDING_2D SAMPLE_BUFFERS SAMPLES SAMPLE_COVERAGE_VALUE
    SAMPLE_COVERAGE_INVERT COMPRESSED_TEXTURE_FORMATS DONT_CARE FASTEST
    NICEST GENERATE_MIPMAP_HINT BYTE UNSIGNED_BYTE
    SHORT UNSIGNED_SHORT INT UNSIGNED_INT
    FLOAT DEPTH_COMPONENT ALPHA RGB
    RGBA LUMINANCE LUMINANCE_ALPHA UNSIGNED_SHORT_4_4_4_4
    UNSIGNED_SHORT_5_5_5_1 UNSIGNED_SHORT_5_6_5 MAX_VERTEX_ATTRIBS MAX_VERTEX_UNIFORM_VECTORS
    MAX_VARYING_VECTORS MAX_COMBINED_TEXTURE_IMAGE_UNITS MAX_VERTEX_TEXTURE_IMAGE_UNITS MAX_TEXTURE_IMAGE_UNITS
    MAX_FRAGMENT_UNIFORM_VECTORS DELETE_STATUS LINK_STATUS VALIDATE_STATUS
    ATTACHED_SHADERS ACTIVE_UNIFORMS ACTIVE_ATTRIBUTES SHADING_LANGUAGE_VERSION
    CURRENT_PROGRAM NEVER LESS EQUAL
    LEQUAL GREATER NOTEQUAL GEQUAL
    ALWAYS KEEP REPLACE INCR
    DECR INVERT INCR_WRAP DECR_WRAP
    VENDOR RENDERER VERSION NEAREST
    LINEAR NEAREST_MIPMAP_NEAREST LINEAR_MIPMAP_NEAREST NEAREST_MIPMAP_LINEAR
    LINEAR_MIPMAP_LINEAR TEXTURE_MAG_FILTER TEXTURE_MIN_FILTER TEXTURE_WRAP_S
    TEXTURE_WRAP_T TEXTURE_2D TEXTURE TEXTURE_CUBE_MAP
    TEXTURE_BINDING_CUBE_MAP TEXTURE_CUBE_MAP_POSITIVE_X TEXTURE_CUBE_MAP_NEGATIVE_X TEXTURE_CUBE_MAP_POSITIVE_Y
    TEXTURE_CUBE_MAP_NEGATIVE_Y TEXTURE_CUBE_MAP_POSITIVE_Z TEXTURE_CUBE_MAP_NEGATIVE_Z MAX_CUBE_MAP_TEXTURE_SIZE
    TEXTURE0 ACTIVE_TEXTURE REPEAT CLAMP_TO_EDGE
    MIRRORED_REPEAT FLOAT_VEC2 FLOAT_VEC3 FLOAT_VEC4
    INT_VEC2 INT_VEC3 INT_VEC4 BOOL
    BOOL_VEC2 BOOL_VEC3 BOOL_VEC4 FLOAT_MAT2
    FLOAT_MAT3 FLOAT_MAT4 SAMPLER_2D SAMPLER_CUBE
    VERTEX_ATTRIB_ARRAY_ENABLED VERTEX_ATTRIB_ARRAY_SIZE VERTEX_ATTRIB_ARRAY_STRIDE VERTEX_ATTRIB_ARRAY_TYPE
    VERTEX_ATTRIB_ARRAY_NORMALIZED VERTEX_ATTRIB_ARRAY_POINTER VERTEX_ATTRIB_ARRAY_BUFFER_BINDING IMPLEMENTATION_COLOR_READ_TYPE
    IMPLEMENTATION_COLOR_READ_FORMAT FRAMEBUFFER RENDERBUFFER RGBA4
    RGB5_A1 RGB565 DEPTH_COMPONENT16 STENCIL_INDEX8
    DEPTH_STENCIL RENDERBUFFER_WIDTH RENDERBUFFER_HEIGHT RENDERBUFFER_INTERNAL_FORMAT
    RENDERBUFFER_RED_SIZE RENDERBUFFER_GREEN_SIZE RENDERBUFFER_BLUE_SIZE RENDERBUFFER_ALPHA_SIZE
    RENDERBUFFER_DEPTH_SIZE RENDERBUFFER_STENCIL_SIZE FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE FRAMEBUFFER_ATTACHMENT_OBJECT_NAME
    FRAMEBUFFER_ATTACHMENT_TEXTURE_LEVEL FRAMEBUFFER_ATTACHMENT_TEXTURE_CUBE_MAP_FACE COLOR_ATTACHMENT0 DEPTH_ATTACHMENT
    STENCIL_ATTACHMENT DEPTH_STENCIL_ATTACHMENT NONE FRAMEBUFFER_COMPLETE
    FRAMEBUFFER_INCOMPLETE_ATTACHMENT FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT FRAMEBUFFER_INCOMPLETE_DIMENSIONS FRAMEBUFFER_UNSUPPORTED
    FRAMEBUFFER_BINDING RENDERBUFFER_BINDING MAX_RENDERBUFFER_SIZE UNPACK_FLIP_Y_WEBGL
    UNPACK_PREMULTIPLY_ALPHA_WEBGL UNPACK_COLORSPACE_CONVERSION_WEBGL BROWSER_DEFAULT_WEBGL
    FRAGMENT_SHADER VERTEX_SHADER SHADER_TYPE TEXTURE1
    TEXTURE2 TEXTURE3 TEXTURE4 TEXTURE5
    TEXTURE6 TEXTURE7 TEXTURE8 TEXTURE9
    TEXTURE10 TEXTURE11 TEXTURE12 TEXTURE13
    TEXTURE14 TEXTURE15 TEXTURE16 TEXTURE17
    TEXTURE18 TEXTURE19 TEXTURE20 TEXTURE21
    TEXTURE22 TEXTURE23 TEXTURE24 TEXTURE25
    TEXTURE26 TEXTURE27 TEXTURE28 TEXTURE29
    TEXTURE30 TEXTURE31 COMPILE_STATUS LOW_FLOAT
    MEDIUM_FLOAT HIGH_FLOAT LOW_INT MEDIUM_INT
    HIGH_INT RGB8 RGBA8)
  "Names of every constant above.")

(provide 'nl-webgl-const)
;;; nl-webgl-const.el ends here
