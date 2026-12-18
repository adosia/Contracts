/**
 * QR encoder for Lightning invoices, drawn on a canvas.
 *
 * The riverArk API returns the BOLT11 string and no image, so the payment page
 * draws the code itself. Scope is what a bolt11 needs and no more: error
 * correction level M, versions 1 to 25, alphanumeric mode for an uppercased
 * invoice, byte mode for anything else, and the standard mask selection.
 *
 * Uppercase is the point. A bolt11 string is digits and lowercase letters, so
 * once uppercased it fits alphanumeric mode at 5.5 bits a character instead of
 * 8. The symbol comes out about a third smaller, which is what lets a phone
 * camera lock on from a normal distance, and the longest invoice the API will
 * return (1024 characters) still fits.
 *
 * Mask selection uses the four penalty rules of ISO/IEC 18004 and picks the
 * lowest score, the same way every reference encoder does. A fixed mask is
 * valid but can leave runs and blocks that make a code harder to read off a
 * screen.
 *
 * Exposed as window.riverarkQR (and module.exports for the test suite).
 */
( function ( root, factory ) {
	'use strict';

	var api = factory();

	if ( 'object' === typeof module && module.exports ) {
		module.exports = api;
	}
	if ( root ) {
		root.riverarkQR = api;
	}
}( 'undefined' !== typeof window ? window : null, function () {
	'use strict';

	var ALNUM = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:';
	var ALNUM_TEST = /^[0-9A-Z $%*+\-.\/:]*$/;
	var MODE_ALNUM = 2;
	var MODE_BYTE = 4;
	var MAX_VERSION = 25;

	// Level M, by version: [ total codewords, EC codewords per block, blocks ].
	var SPEC = [
		null,
		[ 26, 10, 1 ], [ 44, 16, 1 ], [ 70, 26, 1 ], [ 100, 18, 2 ], [ 134, 24, 2 ],
		[ 172, 16, 4 ], [ 196, 18, 4 ], [ 242, 22, 4 ], [ 292, 22, 5 ], [ 346, 26, 5 ],
		[ 404, 30, 5 ], [ 466, 22, 8 ], [ 532, 22, 9 ], [ 581, 24, 9 ], [ 655, 24, 10 ],
		[ 733, 28, 10 ], [ 815, 28, 11 ], [ 901, 26, 13 ], [ 991, 26, 14 ], [ 1085, 26, 16 ],
		[ 1156, 26, 17 ], [ 1258, 28, 17 ], [ 1364, 28, 18 ], [ 1474, 28, 20 ], [ 1588, 28, 21 ]
	];

	/* ------------------------------------------------------------------ */
	/* GF(256) arithmetic for Reed-Solomon                                */
	/* ------------------------------------------------------------------ */

	var EXP = new Array( 512 );
	var LOG = new Array( 256 );

	( function () {
		var x = 1;
		for ( var i = 0; i < 255; i++ ) {
			EXP[ i ] = x;
			LOG[ x ] = i;
			x <<= 1;
			if ( x & 0x100 ) {
				x ^= 0x11d;
			}
		}
		for ( var j = 255; j < 512; j++ ) {
			EXP[ j ] = EXP[ j - 255 ];
		}
	}() );

	function mul( a, b ) {
		return ( 0 === a || 0 === b ) ? 0 : EXP[ LOG[ a ] + LOG[ b ] ];
	}

	// Generator polynomial of the given degree, highest coefficient first.
	function generator( degree ) {
		var poly = [ 1 ];
		for ( var i = 0; i < degree; i++ ) {
			var next = [];
			for ( var k = 0; k <= poly.length; k++ ) {
				next.push( 0 );
			}
			for ( var j = 0; j < poly.length; j++ ) {
				next[ j ] ^= poly[ j ];
				next[ j + 1 ] ^= mul( poly[ j ], EXP[ i ] );
			}
			poly = next;
		}
		return poly;
	}

	function remainder( data, gen ) {
		var degree = gen.length - 1;
		var rem = [];
		var i, j;
		for ( i = 0; i < degree; i++ ) {
			rem.push( 0 );
		}
		for ( i = 0; i < data.length; i++ ) {
			var factor = data[ i ] ^ rem.shift();
			rem.push( 0 );
			for ( j = 0; j < degree; j++ ) {
				rem[ j ] ^= mul( gen[ j + 1 ], factor );
			}
		}
		return rem;
	}

	/* ------------------------------------------------------------------ */
	/* Data encoding                                                      */
	/* ------------------------------------------------------------------ */

	function appendBits( bits, value, length ) {
		for ( var i = length - 1; i >= 0; i-- ) {
			bits.push( ( value >>> i ) & 1 );
		}
	}

	function utf8Bytes( text ) {
		if ( 'undefined' !== typeof TextEncoder ) {
			return Array.prototype.slice.call( new TextEncoder().encode( text ) );
		}
		var encoded = encodeURIComponent( text );
		var out = [];
		for ( var i = 0; i < encoded.length; i++ ) {
			if ( '%' === encoded.charAt( i ) ) {
				out.push( parseInt( encoded.slice( i + 1, i + 3 ), 16 ) );
				i += 2;
			} else {
				out.push( encoded.charCodeAt( i ) );
			}
		}
		return out;
	}

	function makeSegment( text ) {
		var bits = [];
		var i;

		if ( ALNUM_TEST.test( text ) ) {
			for ( i = 0; i + 1 < text.length; i += 2 ) {
				appendBits( bits, ALNUM.indexOf( text.charAt( i ) ) * 45 + ALNUM.indexOf( text.charAt( i + 1 ) ), 11 );
			}
			if ( i < text.length ) {
				appendBits( bits, ALNUM.indexOf( text.charAt( i ) ), 6 );
			}
			return { mode: MODE_ALNUM, count: text.length, bits: bits };
		}

		var bytes = utf8Bytes( text );
		for ( i = 0; i < bytes.length; i++ ) {
			appendBits( bits, bytes[ i ], 8 );
		}
		return { mode: MODE_BYTE, count: bytes.length, bits: bits };
	}

	function countBits( mode, version ) {
		if ( MODE_ALNUM === mode ) {
			return version < 10 ? 9 : 11;
		}
		return version < 10 ? 8 : 16;
	}

	function dataCapacity( version ) {
		var spec = SPEC[ version ];
		return spec[ 0 ] - spec[ 1 ] * spec[ 2 ];
	}

	function chooseVersion( segment ) {
		for ( var v = 1; v <= MAX_VERSION; v++ ) {
			var cb = countBits( segment.mode, v );
			var needed = 4 + cb + segment.bits.length;
			if ( segment.count < Math.pow( 2, cb ) && needed <= dataCapacity( v ) * 8 ) {
				return v;
			}
		}
		return 0;
	}

	function dataCodewords( segment, version ) {
		var capacity = dataCapacity( version ) * 8;
		var bits = [];
		var i;

		appendBits( bits, segment.mode, 4 );
		appendBits( bits, segment.count, countBits( segment.mode, version ) );
		for ( i = 0; i < segment.bits.length; i++ ) {
			bits.push( segment.bits[ i ] );
		}
		appendBits( bits, 0, Math.min( 4, capacity - bits.length ) );
		appendBits( bits, 0, ( 8 - bits.length % 8 ) % 8 );
		for ( var pad = 0xec; bits.length < capacity; pad ^= 0xec ^ 0x11 ) {
			appendBits( bits, pad, 8 );
		}

		var words = [];
		for ( i = 0; i < bits.length; i += 8 ) {
			var byte = 0;
			for ( var b = 0; b < 8; b++ ) {
				byte = ( byte << 1 ) | bits[ i + b ];
			}
			words.push( byte );
		}
		return words;
	}

	// Split into blocks, append EC to each, then interleave.
	function withErrorCorrection( data, version ) {
		var spec = SPEC[ version ];
		var ecLen = spec[ 1 ];
		var blocks = spec[ 2 ];
		var shortLen = Math.floor( data.length / blocks );
		var longBlocks = data.length % blocks;
		var gen = generator( ecLen );
		var dataBlocks = [];
		var ecBlocks = [];
		var offset = 0;
		var b, i;

		for ( b = 0; b < blocks; b++ ) {
			var len = shortLen + ( b >= blocks - longBlocks ? 1 : 0 );
			var block = data.slice( offset, offset + len );
			offset += len;
			dataBlocks.push( block );
			ecBlocks.push( remainder( block, gen ) );
		}

		var out = [];
		for ( i = 0; i <= shortLen; i++ ) {
			for ( b = 0; b < blocks; b++ ) {
				if ( i < dataBlocks[ b ].length ) {
					out.push( dataBlocks[ b ][ i ] );
				}
			}
		}
		for ( i = 0; i < ecLen; i++ ) {
			for ( b = 0; b < blocks; b++ ) {
				out.push( ecBlocks[ b ][ i ] );
			}
		}
		return out;
	}

	/* ------------------------------------------------------------------ */
	/* Matrix                                                             */
	/* ------------------------------------------------------------------ */

	function Matrix( version ) {
		this.version = version;
		this.size = version * 4 + 17;
		this.modules = [];
		this.reserved = [];
		for ( var r = 0; r < this.size; r++ ) {
			var row = [];
			var res = [];
			for ( var c = 0; c < this.size; c++ ) {
				row.push( 0 );
				res.push( false );
			}
			this.modules.push( row );
			this.reserved.push( res );
		}
	}

	Matrix.prototype.setFunction = function ( row, col, dark ) {
		this.modules[ row ][ col ] = dark ? 1 : 0;
		this.reserved[ row ][ col ] = true;
	};

	Matrix.prototype.drawFunctionPatterns = function () {
		var size = this.size;
		var i, j;

		// Timing patterns first; the finders below overwrite their ends.
		for ( i = 0; i < size; i++ ) {
			this.setFunction( 6, i, 0 === i % 2 );
			this.setFunction( i, 6, 0 === i % 2 );
		}

		this.drawFinder( 3, 3 );
		this.drawFinder( 3, size - 4 );
		this.drawFinder( size - 4, 3 );

		// Alignment patterns at every grid intersection except the three
		// that sit under a finder. The ones on the timing lines are kept.
		var centres = alignmentCentres( this.version );
		var last = centres.length - 1;
		for ( i = 0; i < centres.length; i++ ) {
			for ( j = 0; j < centres.length; j++ ) {
				if ( ( 0 === i && 0 === j ) || ( 0 === i && last === j ) || ( last === i && 0 === j ) ) {
					continue;
				}
				this.drawAlignment( centres[ i ], centres[ j ] );
			}
		}

		// Reserve the format areas (and the dark module) now; the real bits
		// go in once the mask is chosen.
		this.drawFormatBits( 0 );
		this.drawVersionBits();
	};

	Matrix.prototype.drawFinder = function ( row, col ) {
		for ( var dr = -4; dr <= 4; dr++ ) {
			for ( var dc = -4; dc <= 4; dc++ ) {
				var r = row + dr;
				var c = col + dc;
				if ( r < 0 || c < 0 || r >= this.size || c >= this.size ) {
					continue;
				}
				var dist = Math.max( Math.abs( dr ), Math.abs( dc ) );
				this.setFunction( r, c, 2 !== dist && 4 !== dist );
			}
		}
	};

	Matrix.prototype.drawAlignment = function ( row, col ) {
		for ( var dr = -2; dr <= 2; dr++ ) {
			for ( var dc = -2; dc <= 2; dc++ ) {
				this.setFunction( row + dr, col + dc, 1 !== Math.max( Math.abs( dr ), Math.abs( dc ) ) );
			}
		}
	};

	/**
	 * Both copies of the 15-bit format information: level M with the given
	 * mask, BCH(15,5) with generator 0x537, masked with 0x5412.
	 *
	 * Bit 0 is the least significant. The first copy runs from (0,8) down the
	 * column for bits 0 to 7, then along row 8 to (8,0) for bits 8 to 14. The
	 * second copy runs along row 8 from the right edge for bits 0 to 7, then
	 * up column 8 from (size-7) to the bottom for bits 8 to 14.
	 */
	Matrix.prototype.drawFormatBits = function ( mask ) {
		var size = this.size;
		var data = mask; // Level M is 0b00 in the top two bits.
		var rem = data;
		var i;

		for ( i = 0; i < 10; i++ ) {
			rem = ( rem << 1 ) ^ ( ( rem >>> 9 ) * 0x537 );
		}
		var bits = ( ( data << 10 ) | rem ) ^ 0x5412;

		for ( i = 0; i <= 5; i++ ) {
			this.setFunction( i, 8, bitAt( bits, i ) );
		}
		this.setFunction( 7, 8, bitAt( bits, 6 ) );
		this.setFunction( 8, 8, bitAt( bits, 7 ) );
		this.setFunction( 8, 7, bitAt( bits, 8 ) );
		for ( i = 9; i < 15; i++ ) {
			this.setFunction( 8, 14 - i, bitAt( bits, i ) );
		}

		for ( i = 0; i < 8; i++ ) {
			this.setFunction( 8, size - 1 - i, bitAt( bits, i ) );
		}
		for ( i = 8; i < 15; i++ ) {
			this.setFunction( size - 15 + i, 8, bitAt( bits, i ) );
		}

		// The dark module is a function pattern, not a format bit.
		this.setFunction( size - 8, 8, true );
	};

	// Version information, versions 7 and up: BCH(18,6) with generator 0x1f25.
	Matrix.prototype.drawVersionBits = function () {
		if ( this.version < 7 ) {
			return;
		}
		var rem = this.version;
		var i;
		for ( i = 0; i < 12; i++ ) {
			rem = ( rem << 1 ) ^ ( ( rem >>> 11 ) * 0x1f25 );
		}
		var bits = ( this.version << 12 ) | rem;

		for ( i = 0; i < 18; i++ ) {
			var bit = bitAt( bits, i );
			var a = this.size - 11 + ( i % 3 );
			var b = Math.floor( i / 3 );
			this.setFunction( b, a, bit );
			this.setFunction( a, b, bit );
		}
	};

	// Zigzag placement in two-column strips from the right, skipping the
	// vertical timing column. Remainder bits stay light.
	Matrix.prototype.drawCodewords = function ( words ) {
		var size = this.size;
		var total = words.length * 8;
		var index = 0;

		for ( var right = size - 1; right >= 1; right -= 2 ) {
			if ( 6 === right ) {
				right = 5;
			}
			var upward = 0 === ( ( right + 1 ) & 2 );
			for ( var vert = 0; vert < size; vert++ ) {
				var row = upward ? size - 1 - vert : vert;
				for ( var j = 0; j < 2; j++ ) {
					var col = right - j;
					if ( this.reserved[ row ][ col ] ) {
						continue;
					}
					if ( index < total ) {
						this.modules[ row ][ col ] = ( words[ index >>> 3 ] >>> ( 7 - ( index & 7 ) ) ) & 1;
						index++;
					}
				}
			}
		}
	};

	// XOR a mask pattern over the data area. Applying it twice undoes it.
	Matrix.prototype.applyMask = function ( mask ) {
		for ( var row = 0; row < this.size; row++ ) {
			for ( var col = 0; col < this.size; col++ ) {
				if ( ! this.reserved[ row ][ col ] && maskHit( mask, row, col ) ) {
					this.modules[ row ][ col ] ^= 1;
				}
			}
		}
	};

	Matrix.prototype.penalty = function () {
		var size = this.size;
		var m = this.modules;
		var result = 0;
		var row, col;

		result += linePenalty( size, function ( a, b ) { return m[ a ][ b ]; } );
		result += linePenalty( size, function ( a, b ) { return m[ b ][ a ]; } );

		// 2x2 blocks of one colour.
		for ( row = 0; row < size - 1; row++ ) {
			for ( col = 0; col < size - 1; col++ ) {
				var c = m[ row ][ col ];
				if ( c === m[ row ][ col + 1 ] && c === m[ row + 1 ][ col ] && c === m[ row + 1 ][ col + 1 ] ) {
					result += 3;
				}
			}
		}

		// Balance of dark and light: 10 points per 5% step away from 50%.
		var dark = 0;
		for ( row = 0; row < size; row++ ) {
			for ( col = 0; col < size; col++ ) {
				dark += m[ row ][ col ];
			}
		}
		var total = size * size;
		result += ( Math.ceil( Math.abs( dark * 20 - total * 10 ) / total ) - 1 ) * 10;

		return result;
	};

	function bitAt( value, i ) {
		return 1 === ( ( value >>> i ) & 1 );
	}

	function maskHit( mask, row, col ) {
		switch ( mask ) {
			case 0: return 0 === ( row + col ) % 2;
			case 1: return 0 === row % 2;
			case 2: return 0 === col % 3;
			case 3: return 0 === ( row + col ) % 3;
			case 4: return 0 === ( Math.floor( row / 2 ) + Math.floor( col / 3 ) ) % 2;
			case 5: return 0 === ( row * col ) % 2 + ( row * col ) % 3;
			case 6: return 0 === ( ( row * col ) % 2 + ( row * col ) % 3 ) % 2;
			default: return 0 === ( ( row + col ) % 2 + ( row * col ) % 3 ) % 2;
		}
	}

	/**
	 * Rules 1 and 3 along every line: runs of five or more of one colour, and
	 * the 1:1:3:1:1 finder-like pattern with four light modules on one side.
	 * The quiet zone counts as light at both ends of the line.
	 */
	function linePenalty( size, get ) {
		var result = 0;
		for ( var a = 0; a < size; a++ ) {
			var colour = 0;
			var run = 0;
			var history = [ 0, 0, 0, 0, 0, 0, 0 ];
			for ( var b = 0; b < size; b++ ) {
				var cell = get( a, b );
				if ( cell === colour ) {
					run++;
					if ( 5 === run ) {
						result += 3;
					} else if ( run > 5 ) {
						result++;
					}
				} else {
					addHistory( run, history, size );
					if ( ! colour ) {
						result += countFinderLike( history ) * 40;
					}
					colour = cell;
					run = 1;
				}
			}
			if ( colour ) {
				addHistory( run, history, size );
				run = 0;
			}
			addHistory( run + size, history, size );
			result += countFinderLike( history ) * 40;
		}
		return result;
	}

	function addHistory( run, history, size ) {
		if ( 0 === history[ 0 ] ) {
			run += size; // Light quiet zone before the first run.
		}
		history.pop();
		history.unshift( run );
	}

	function countFinderLike( h ) {
		var n = h[ 1 ];
		var core = n > 0 && h[ 2 ] === n && h[ 3 ] === n * 3 && h[ 4 ] === n && h[ 5 ] === n;
		return ( core && h[ 0 ] >= n * 4 && h[ 6 ] >= n ? 1 : 0 ) +
			( core && h[ 6 ] >= n * 4 && h[ 0 ] >= n ? 1 : 0 );
	}

	function alignmentCentres( version ) {
		if ( 1 === version ) {
			return [];
		}
		var count = Math.floor( version / 7 ) + 2;
		var last = version * 4 + 10;
		var step = 32 === version ? 26 : Math.ceil( ( version * 4 + 4 ) / ( count * 2 - 2 ) ) * 2;
		var result = [ 6 ];
		for ( var pos = last; result.length < count; pos -= step ) {
			result.splice( 1, 0, pos );
		}
		return result;
	}

	/* ------------------------------------------------------------------ */
	/* Public API                                                         */
	/* ------------------------------------------------------------------ */

	/**
	 * Encode text into a QR matrix.
	 *
	 * @param {string} text
	 * @param {Object} [options] { mask: 0..7 } forces a mask (tests only).
	 * @return {Object|null} { version, size, mode, mask, modules } or null if it does not fit.
	 */
	function encode( text, options ) {
		var segment = makeSegment( String( text ) );
		var version = chooseVersion( segment );
		if ( ! version ) {
			return null;
		}

		var matrix = new Matrix( version );
		matrix.drawFunctionPatterns();
		matrix.drawCodewords( withErrorCorrection( dataCodewords( segment, version ), version ) );

		var mask = options && 'number' === typeof options.mask ? options.mask : -1;
		if ( mask < 0 || mask > 7 ) {
			var best = Infinity;
			for ( var m = 0; m < 8; m++ ) {
				matrix.applyMask( m );
				matrix.drawFormatBits( m );
				var score = matrix.penalty();
				if ( score < best ) {
					best = score;
					mask = m;
				}
				matrix.applyMask( m );
			}
		}
		matrix.applyMask( mask );
		matrix.drawFormatBits( mask );

		return {
			version: version,
			size: matrix.size,
			mode: MODE_ALNUM === segment.mode ? 'alphanumeric' : 'byte',
			mask: mask,
			modules: matrix.modules
		};
	}

	/**
	 * Draw text as a QR code on a canvas, with a four-module quiet zone,
	 * sized for about 300 CSS pixels and sharp on high-density screens.
	 *
	 * @return {boolean} false if the text does not fit a supported symbol.
	 */
	function draw( canvas, text ) {
		var qr = encode( text );
		if ( ! qr || ! canvas || ! canvas.getContext ) {
			return false;
		}

		var quiet = 4;
		var count = qr.size + quiet * 2;
		var ratio = Math.min( 3, Math.max( 1, ( 'undefined' !== typeof window && window.devicePixelRatio ) || 1 ) );
		var cell = Math.max( 2, Math.floor( ( 300 * ratio ) / count ) );
		var px = count * cell;

		canvas.width = px;
		canvas.height = px;
		canvas.style.width = Math.round( px / ratio ) + 'px';
		canvas.style.maxWidth = '100%';
		canvas.style.height = 'auto';

		var ctx = canvas.getContext( '2d' );
		ctx.fillStyle = '#ffffff';
		ctx.fillRect( 0, 0, px, px );
		ctx.fillStyle = '#000000';
		for ( var r = 0; r < qr.size; r++ ) {
			for ( var c = 0; c < qr.size; c++ ) {
				if ( qr.modules[ r ][ c ] ) {
					ctx.fillRect( ( c + quiet ) * cell, ( r + quiet ) * cell, cell, cell );
				}
			}
		}
		return true;
	}

	return { encode: encode, draw: draw };
} ) );
