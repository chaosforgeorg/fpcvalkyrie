{$include valkyrie.inc}
unit vtextures;
interface
uses Classes, SysUtils, vnode, vimage, vgenerics, vgltypes;

// Owns its decoded image only until Upload; afterwards the GPU texture is the
// sole copy of the pixels.
type TTexture = class( TVObject )
  constructor Create( aImage : TImage );
  procedure Upload( aBlend : Boolean; aIs3D : Boolean = False );
  destructor Destroy; override;
private
  FImage : TImage;
  FGLID  : DWord;
  FSize  : TGLVec2i;
public
  property Size      : TGLVec2i read FSize;
  property GLTexture : DWord    read FGLID;
end;

type TTextureID        = DWord;
type TTextureIDHashMap = specialize TGHashMap<TTextureID>;
type TTextureArray     = specialize TGObjectArray<TTexture>;


type TTextureManager = class( TVObject )
  constructor Create;
  procedure Clear;
  destructor Destroy; override;

  function AddImage( const aID : AnsiString; aImage : TImage ) : TTextureID;
  procedure LoadTextureFolder( const aFolder : AnsiString );
  procedure LoadTextureCallback( aStream : TStream; aName : Ansistring; aSize : DWord );
  procedure Upload;

  function Exists( const aTextureName : AnsiString ) : Boolean;
  function GetTextureID( const aTextureName : AnsiString ) : TTextureID;
  function GetTexture( const aTextureID : TTextureID ) : TTexture;
  function GetTexture( const aTextureName : AnsiString ) : TTexture;
protected
  FTextureIDs : TTextureIDHashMap;
  FTextures   : TTextureArray;
public
  property TextureID[ const aIndex : AnsiString ] : TTextureID read GetTextureID;
  property Texture[ const aID : TTextureID ] : TTexture read GetTexture; default;
  property Textures[ const aIndex : AnsiString ] : TTexture read GetTexture;
end;

implementation

uses vgl3library, vglimage;

constructor TTexture.Create( aImage : TImage );
begin
  FImage := aImage;
  FGLID  := 0;
  FSize  := TGLVec2i.Create( aImage.SizeX, aImage.SizeY );
end;

procedure TTexture.Upload( aBlend : Boolean; aIs3D : Boolean );
var iGLBlend : GLInt;
begin
  Assert( FGLID = 0 );
  if aIs3D then
  begin
    if aBlend
      then iGLBlend := GL_LINEAR
      else iGLBlend := GL_NEAREST;
    glGenTextures( 1, @FGLID );
    glBindTexture( GL_TEXTURE_3D, FGLID );
    glTexParameteri( GL_TEXTURE_3D, GL_TEXTURE_MAG_FILTER, iGLBlend );
    glTexParameteri( GL_TEXTURE_3D, GL_TEXTURE_MIN_FILTER, iGLBlend );
    glTexParameteri( GL_TEXTURE_3D, GL_TEXTURE_WRAP_S, GL_MIRRORED_REPEAT );
    glTexParameteri( GL_TEXTURE_3D, GL_TEXTURE_WRAP_T, GL_MIRRORED_REPEAT );
    glTexParameteri( GL_TEXTURE_3D, GL_TEXTURE_WRAP_R, GL_MIRRORED_REPEAT );
    glTexImage3D( GL_TEXTURE_3D, 0, GL_RGBA8,
      FImage.SizeX div FImage.SizeY, FImage.SizeY, FImage.SizeY, 0,
      GL_RGBA, GL_UNSIGNED_BYTE, FImage.Data );
    glBindTexture( GL_TEXTURE_3D, 0 );
  end
  else
    FGLID := UploadImage( FImage, aBlend );
  FreeAndNil( FImage );
end;

destructor TTexture.Destroy;
begin
  FreeAndNil( FImage );
  UnUploadImage( FGLID );
  inherited Destroy;
end;

{ TTextureManager }

constructor TTextureManager.Create;
begin
  LoadGL3;
  FTextureIDs := TTextureIDHashMap.Create( HashMap_RaiseAll );
  FTextures   := TTextureArray.Create;
end;

procedure TTextureManager.Clear;
begin
  FTextureIDs.Clear;
  FTextures.Clear;
end;

destructor TTextureManager.Destroy;
begin
  FreeAndNil( FTextureIDs );
  FreeAndNil( FTextures );
  inherited Destroy;
end;

function TTextureManager.AddImage( const aID : AnsiString; aImage : TImage ) : TTextureID;
begin
  Result := FTextures.Push( TTexture.Create( aImage ) );
  FTextureIDs[ aID ] := Result;
end;

procedure TTextureManager.LoadTextureFolder( const aFolder : AnsiString );
var iSearchRec : TSearchRec;
begin
  if FindFirst( aFolder + PathDelim + '*.png', faAnyFile, iSearchRec ) = 0 then
  repeat
    AddImage( ChangeFileExt( iSearchRec.Name, '' ), LoadImage( aFolder + PathDelim + iSearchRec.Name ) );
  until FindNext( iSearchRec ) <> 0;
  FindClose( iSearchRec );
end;

procedure TTextureManager.LoadTextureCallback( aStream : TStream; aName : Ansistring; aSize : DWord );
begin
  AddImage( ChangeFileExt( aName, '' ), LoadImage( aStream, aSize ) );
end;

procedure TTextureManager.Upload;
var iTexture : TTexture;
begin
  for iTexture in FTextures do
    if iTexture.GLTexture = 0 then
      iTexture.Upload( False );
end;

function TTextureManager.Exists( const aTextureName : AnsiString ) : Boolean;
begin
  Exit( FTextureIDs.Exists( aTextureName ) );
end;

function TTextureManager.GetTextureID( const aTextureName : AnsiString ) : TTextureID;
begin
  Exit( FTextureIDs[ aTextureName ] );
end;

function TTextureManager.GetTexture( const aTextureID : TTextureID ) : TTexture;
begin
  Exit( FTextures[ aTextureID-1 ] );
end;

function TTextureManager.GetTexture( const aTextureName : AnsiString ) : TTexture;
begin
  Exit( FTextures[ FTextureIDs[ aTextureName ]-1 ] );
end;

end.
