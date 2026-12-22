{$INCLUDE valkyrie.inc}
// @abstract(Minimal read-only MPQ archive support for Valkyrie)
// @author(Kornel Kisielewicz <epyon@chaosforge.org>)
//
// Reads the uncompressed files of format 1 MPQ archives, which covers all sound,
// voice and music in the original Diablo's DIABDAT.MPQ. Compressed files are
// refused; docs/VSTORM_PKWARE.md describes how to add them.
//
// The format was worked out from StormLib (MIT license), Copyright (c)
// 1999-2013 Ladislav Zezula, http://www.zezula.net/en/mpq/stormlib.html
unit vstorm;
interface

uses Classes, SysUtils;

type EStormError = class( Exception );

type TStormHash = packed record
    NameA  : DWord;
    NameB  : DWord;
    Locale : DWord;
    Block  : DWord;
  end;

type TStormBlock = packed record
    Position   : DWord;
    PackedSize : DWord;
    Size       : DWord;
    Flags      : DWord;
  end;

// File names are case-insensitive, and accept both slashes as separators.
type TStormArchive = class
    // Opens the archive, raises an exception if it can't be read.
    constructor Create( const aFileName : AnsiString );
    // Returns whether the archive has the given file.
    function FileExists( const aFileName : AnsiString ) : Boolean;
    // Returns the file contents, owned by the caller, or nil if there is no such
    // file. Raises EStormError if the file is stored in an unsupported way.
    function OpenFile( const aFileName : AnsiString ) : TStream;
    destructor Destroy; override;
  private
    function FindBlock( const aFileName : AnsiString ) : Integer;
  private
    FFile       : TFileStream;
    FSectorSize : DWord;
    FHashes     : array of TStormHash;
    FBlocks     : array of TStormBlock;
  end;

implementation

const MPQ_SIGNATURE      = $1A51504D; // 'MPQ'#26
      MPQ_FILE_ENCRYPTED = $00010000;
      MPQ_FILE_EXISTS    = $80000000;
      MPQ_FILE_SUPPORTED = MPQ_FILE_ENCRYPTED or MPQ_FILE_EXISTS;
      MPQ_HASH_FREE      = $FFFFFFFF;

      // Offsets of the crypt table sections
      HASH_INDEX  = $000;
      HASH_NAME_A = $100;
      HASH_NAME_B = $200;
      HASH_KEY    = $300;
      HASH_CRYPT  = $400;

type TStormHeader = packed record
    Signature   : DWord;
    HeaderSize  : DWord;
    ArchiveSize : DWord;
    Version     : Word;
    SectorShift : Word;
    HashPos     : DWord;
    BlockPos    : DWord;
    HashCount   : DWord;
    BlockCount  : DWord;
  end;

var CryptTable : array[ 0..$4FF ] of DWord;

// The hashing and encryption rely on 32-bit overflow.
{$PUSH}
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}

procedure InitializeCryptTable;
var iSeed    : DWord;
    iHigh    : DWord;
    iIndex   : Integer;
    iSection : Integer;
begin
  iSeed := $00100001;
  for iIndex := 0 to 255 do
    for iSection := 0 to 4 do
    begin
      iSeed := ( iSeed * 125 + 3 ) mod $2AAAAB;
      iHigh := ( iSeed and $FFFF ) shl 16;
      iSeed := ( iSeed * 125 + 3 ) mod $2AAAAB;
      CryptTable[ iSection * 256 + iIndex ] := iHigh or ( iSeed and $FFFF );
    end;
end;

function HashString( const aString : AnsiString; aSection : DWord ) : DWord;
var iSeed : DWord;
    iChar : Char;
    iByte : Byte;
begin
  Result := $7FED7FED;
  iSeed  := $EEEEEEEE;
  for iChar in aString do
  begin
    if iChar = '/'
      then iByte := Ord( '\' )
      else iByte := Ord( UpCase( iChar ) );
    Result := CryptTable[ aSection + iByte ] xor DWord( Result + iSeed );
    iSeed  := iByte + Result + iSeed + ( iSeed shl 5 ) + 3;
  end;
end;

procedure Decrypt( aData : PDWord; aSize : DWord; aKey : DWord );
var iSeed  : DWord;
    iCount : DWord;
begin
  iSeed := $EEEEEEEE;
  // Trailing bytes that don't fill a DWord are not encrypted.
  for iCount := 1 to aSize div 4 do
  begin
    iSeed  := iSeed + CryptTable[ HASH_CRYPT + ( aKey and $FF ) ];
    aData^ := aData^ xor DWord( aKey + iSeed );
    aKey   := DWord( DWord( ( not aKey ) shl 21 ) + $11111111 ) or ( aKey shr 11 );
    iSeed  := aData^ + iSeed + ( iSeed shl 5 ) + 3;
    Inc( aData );
  end;
end;

{$POP}

{ TStormArchive }

constructor TStormArchive.Create( const aFileName : AnsiString );
var iHeader : TStormHeader;

  procedure ReadTable( aPosition : DWord; aData : Pointer; aSize : DWord; const aKey : AnsiString );
  begin
    FFile.Position := aPosition;
    FFile.ReadBuffer( aData^, aSize );
    Decrypt( aData, aSize, HashString( aKey, HASH_KEY ) );
  end;

begin
  inherited Create;
  FFile := TFileStream.Create( aFileName, fmOpenRead or fmShareDenyWrite );
  FFile.ReadBuffer( iHeader, SizeOf( iHeader ) );
  if ( iHeader.Signature <> MPQ_SIGNATURE ) or ( iHeader.Version <> 0 ) or
     ( iHeader.HashCount = 0 ) or ( iHeader.BlockCount = 0 ) then
    raise EStormError.Create( 'Not a supported MPQ archive!' );

  FSectorSize := 512 shl iHeader.SectorShift;
  SetLength( FHashes, iHeader.HashCount );
  SetLength( FBlocks, iHeader.BlockCount );
  ReadTable( iHeader.HashPos,  @FHashes[0], iHeader.HashCount  * SizeOf( TStormHash ),  '(hash table)' );
  ReadTable( iHeader.BlockPos, @FBlocks[0], iHeader.BlockCount * SizeOf( TStormBlock ), '(block table)' );
end;

destructor TStormArchive.Destroy;
begin
  FreeAndNil( FFile );
  inherited Destroy;
end;

function TStormArchive.FindBlock( const aFileName : AnsiString ) : Integer;
var iNameA : DWord;
    iNameB : DWord;
    iIndex : DWord;
    iCount : Integer;
begin
  iNameA := HashString( aFileName, HASH_NAME_A );
  iNameB := HashString( aFileName, HASH_NAME_B );
  iIndex := HashString( aFileName, HASH_INDEX );
  for iCount := 0 to High( FHashes ) do
  begin
    // The hash table size is always a power of two.
    iIndex := iIndex and High( FHashes );
    with FHashes[ iIndex ] do
    begin
      if Block = MPQ_HASH_FREE then Break;
      if ( NameA = iNameA ) and ( NameB = iNameB ) and ( Block <= High( FBlocks ) ) and
         ( FBlocks[ Block ].Flags and MPQ_FILE_EXISTS <> 0 ) then Exit( Block );
    end;
    Inc( iIndex );
  end;
  Exit( -1 );
end;

function TStormArchive.FileExists( const aFileName : AnsiString ) : Boolean;
begin
  Exit( FindBlock( aFileName ) >= 0 );
end;

function TStormArchive.OpenFile( const aFileName : AnsiString ) : TStream;
var iIndex  : Integer;
    iBlock  : TStormBlock;
    iStream : TMemoryStream;
    iKey    : DWord;
    iOffset : DWord;
    iSize   : DWord;
begin
  iIndex := FindBlock( aFileName );
  if iIndex < 0 then Exit( nil );
  iBlock := FBlocks[ iIndex ];
  if iBlock.Flags and not DWord( MPQ_FILE_SUPPORTED ) <> 0 then
    raise EStormError.CreateFmt( 'Unsupported MPQ file format (flags $%x)!', [ Int64( iBlock.Flags ) ] );

  iStream := TMemoryStream.Create;
  try
    iStream.Size   := iBlock.Size;
    FFile.Position := iBlock.Position;
    FFile.ReadBuffer( iStream.Memory^, iBlock.Size );
    if iBlock.Flags and MPQ_FILE_ENCRYPTED <> 0 then
    begin
      // The key is the name without its path, increased by one for each sector.
      iKey    := HashString( Copy( aFileName, LastDelimiter( '/\', aFileName ) + 1, Length( aFileName ) ), HASH_KEY );
      iOffset := 0;
      while iOffset < iBlock.Size do
      begin
        iSize := iBlock.Size - iOffset;
        if iSize > FSectorSize then iSize := FSectorSize;
        Decrypt( PDWord( PByte( iStream.Memory ) + iOffset ), iSize, DWord( ( Int64( iKey ) + iOffset div FSectorSize ) and $FFFFFFFF ) );
        iOffset := iOffset + iSize;
      end;
    end;
  except
    iStream.Free;
    raise;
  end;
  Exit( iStream );
end;

initialization

InitializeCryptTable;

end.
