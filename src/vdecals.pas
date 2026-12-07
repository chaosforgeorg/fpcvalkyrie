{$INCLUDE valkyrie.inc}
// @abstract(Decal store for Valkyrie)
//
// Decals are sprites left on a cell map, kept at pixel positions. Each is
// shown from a presentation time, on the owner's clock: the store only
// compares times. The store is bounded; when it is full, the oldest decal is
// dropped. A count of the decals on each cell lets clearing skip empty cells.
// Decals are kept in the order they were added, which is their draw order.
//
//  @html <div class="license">
//  This library is free software; you can redistribute it and/or modify it
//  under the terms of the GNU Library General Public License as published by
//  the Free Software Foundation; either version 2 of the License, or (at your
//  option) any later version.
//
//  This program is distributed in the hope that it will be useful, but WITHOUT
//  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
//  FITNESS FOR A PARTICULAR PURPOSE. See the GNU Library General Public License
//  for more details.
//
//  You should have received a copy of the GNU Library General Public License
//  along with this library; if not, write to the Free Software Foundation,
//  Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
//  @html </div>
unit vdecals;
interface
uses classes, vgenerics, vvector, vrltools;

type TDecal = record
  Position : TVec2i;
  Sprite   : DWord;
  ShowAt   : QWord;
end;

type TDecalBuffer = specialize TGRingBuffer< TDecal >;

type TDecalStore = class
  // aArea is the map in cells, each aCellSize pixels wide; at most
  // aCapacity decals are kept.
  constructor Create( const aArea : TArea; aCellSize : Integer; aCapacity : Integer );
  // Adds a decal shown from aShowAt.
  procedure Add( const aPosition : TVec2i; aSprite : DWord; aShowAt : QWord );
  // Removes the decals on aCoord.
  procedure ClearCell( const aCoord : TCoord2D );
  // Ends all timing: every decal is shown.
  procedure Synchronize;
  procedure Clear;
  // Saves and loads the decals without their timing, as Synchronize leaves
  // them; loading replaces the decals.
  procedure WriteToStream( aStream : TStream );
  procedure ReadFromStream( aStream : TStream );
  // Whether a decal still appears after aTime.
  function Pending( aTime : QWord ) : Boolean;
  // The cell a decal at aPosition lies on.
  function CellOf( const aPosition : TVec2i ) : TCoord2D;
  class function Shown( const aDecal : TDecal; aTime : QWord ) : Boolean; static; inline;
  destructor Destroy; override;
private
  FArea     : TArea;
  FWidth    : Integer;
  FCellSize : Integer;
  FData     : TDecalBuffer;
  // Decals on each cell of FArea.
  FCounts   : array of Word;
  // The latest time any decal appears at.
  FLastDue  : QWord;
  function CountIndex( const aCoord : TCoord2D; out aIndex : Integer ) : Boolean;
public
  property Data : TDecalBuffer read FData;
end;

implementation

uses sysutils, math;

constructor TDecalStore.Create( const aArea : TArea; aCellSize : Integer; aCapacity : Integer );
begin
  inherited Create;
  FArea     := aArea;
  FWidth    := aArea.B.X - aArea.A.X + 1;
  FCellSize := aCellSize;
  FData     := TDecalBuffer.Create( aCapacity );
  SetLength( FCounts, FWidth * ( aArea.B.Y - aArea.A.Y + 1 ) );
  Clear;
end;

function TDecalStore.CellOf( const aPosition : TVec2i ) : TCoord2D;
begin
  Exit( NewCoord2D( ( aPosition.X + FCellSize div 2 ) div FCellSize, ( aPosition.Y + FCellSize div 2 ) div FCellSize ) );
end;

class function TDecalStore.Shown( const aDecal : TDecal; aTime : QWord ) : Boolean; inline;
begin
  Exit( aDecal.ShowAt <= aTime );
end;

function TDecalStore.CountIndex( const aCoord : TCoord2D; out aIndex : Integer ) : Boolean;
begin
  aIndex := -1;
  if not FArea.Contains( aCoord ) then Exit( False );
  aIndex := ( aCoord.Y - FArea.A.Y ) * FWidth + ( aCoord.X - FArea.A.X );
  Exit( True );
end;

procedure TDecalStore.Add( const aPosition : TVec2i; aSprite : DWord; aShowAt : QWord );
var iDecal : TDecal;
    iIndex : Integer;
begin
  // A full buffer drops its oldest decal.
  if ( FData.Size = FData.Capacity ) and CountIndex( CellOf( FData.Front.Position ), iIndex ) then
    Dec( FCounts[ iIndex ] );
  iDecal.Position := aPosition;
  iDecal.Sprite   := aSprite;
  iDecal.ShowAt   := aShowAt;
  FData.PushBack( iDecal );
  if CountIndex( CellOf( aPosition ), iIndex ) then Inc( FCounts[ iIndex ] );
  FLastDue := Max( FLastDue, aShowAt );
end;

procedure TDecalStore.ClearCell( const aCoord : TCoord2D );
var iKept  : array of TDecal;
    iDecal : TDecal;
    iIndex : Integer;
    iCount : Integer;
    i      : Integer;
begin
  if not CountIndex( aCoord, iIndex ) then Exit;
  if FCounts[ iIndex ] = 0 then Exit;
  iKept := nil;
  SetLength( iKept, FData.Size );
  iCount := 0;
  for iDecal in FData do
    if not ( CellOf( iDecal.Position ) = aCoord ) then
    begin
      iKept[ iCount ] := iDecal;
      Inc( iCount );
    end;
  FData.Clear;
  for i := 0 to iCount - 1 do
    FData.PushBack( iKept[i] );
  FCounts[ iIndex ] := 0;
end;

procedure TDecalStore.Synchronize;
var i      : Integer;
    iDecal : TDecal;
begin
  if FLastDue = 0 then Exit;
  for i := 0 to FData.Size - 1 do
  begin
    iDecal := FData[i];
    if iDecal.ShowAt <> 0 then
    begin
      iDecal.ShowAt := 0;
      FData[i] := iDecal;
    end;
  end;
  FLastDue := 0;
end;

procedure TDecalStore.Clear;
begin
  FData.Clear;
  if Length( FCounts ) > 0 then FillChar( FCounts[0], Length( FCounts ) * SizeOf( Word ), 0 );
  FLastDue := 0;
end;

function TDecalStore.Pending( aTime : QWord ) : Boolean;
begin
  Exit( FLastDue > aTime );
end;

procedure TDecalStore.WriteToStream( aStream : TStream );
var iDecal : TDecal;
begin
  aStream.WriteDWord( FData.Size );
  for iDecal in FData do
  begin
    aStream.WriteDWord( DWord( iDecal.Position.X ) );
    aStream.WriteDWord( DWord( iDecal.Position.Y ) );
    aStream.WriteDWord( iDecal.Sprite );
  end;
end;

procedure TDecalStore.ReadFromStream( aStream : TStream );
var iCount    : DWord;
    i         : Integer;
    iPosition : TVec2i;
    iSprite   : DWord;
begin
  Clear;
  iCount := aStream.ReadDWord;
  for i := 1 to iCount do
  begin
    iPosition.X := LongInt( aStream.ReadDWord );
    iPosition.Y := LongInt( aStream.ReadDWord );
    iSprite     := aStream.ReadDWord;
    Add( iPosition, iSprite, 0 );
  end;
end;

destructor TDecalStore.Destroy;
begin
  FreeAndNil( FData );
  inherited Destroy;
end;

end.
