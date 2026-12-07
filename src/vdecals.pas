{$INCLUDE valkyrie.inc}
// @abstract(Timed decal store for Valkyrie)
//
// Decals are sprites left on a cell map, kept at pixel positions. Each is
// shown from a presentation time and, once its cell is cleared, until one.
// Times are the owner's presentation clock: the store only compares them.
// The store is bounded; when it is full, the oldest decal is dropped. A
// count of the decals on each cell lets clearing skip empty cells.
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

const DecalNever = High( QWord );

type TDecal = record
  Position : TVec2i;
  Sprite   : DWord;
  // Shown from ShowAt until HideAt; HideAt is DecalNever until the cell is
  // cleared.
  ShowAt   : QWord;
  HideAt   : QWord;
end;

type TDecalBuffer = specialize TGRingBuffer< TDecal >;

type TDecalStore = class
  // aArea is the map in cells, each aCellSize pixels wide; at most
  // aCapacity decals are kept.
  constructor Create( const aArea : TArea; aCellSize : Integer; aCapacity : Integer );
  // Adds a decal shown from aShowAt.
  procedure Add( const aPosition : TVec2i; aSprite : DWord; aShowAt : QWord );
  // The decals on aCoord are no longer shown from aAt.
  procedure ClearCell( const aCoord : TCoord2D; aAt : QWord );
  // Drops the decals no longer shown at aTime.
  procedure Update( aTime : QWord );
  // Ends all timing: every decal is shown, and cleared ones are dropped.
  procedure Synchronize;
  procedure Clear;
  // Saves and loads the decals without their timing, as Synchronize leaves
  // them; loading replaces the decals.
  procedure WriteToStream( aStream : TStream );
  procedure ReadFromStream( aStream : TStream );
  // Whether a decal still appears or disappears after aTime.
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
  // Decals not yet cleared on each cell of FArea.
  FCounts   : array of Word;
  // The earliest HideAt of the decals, and the latest time any decal
  // appears or disappears at.
  FNextHide : QWord;
  FLastDue  : QWord;
  function CountIndex( const aDecal : TDecal; out aIndex : Integer ) : Boolean;
  procedure Uncount( const aDecal : TDecal );
  procedure DropHidden( aTime : QWord );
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
  Exit( ( aDecal.ShowAt <= aTime ) and ( aTime < aDecal.HideAt ) );
end;

function TDecalStore.CountIndex( const aDecal : TDecal; out aIndex : Integer ) : Boolean;
var iCell : TCoord2D;
begin
  aIndex := -1;
  if aDecal.HideAt <> DecalNever then Exit( False );
  iCell := CellOf( aDecal.Position );
  if not FArea.Contains( iCell ) then Exit( False );
  aIndex := ( iCell.Y - FArea.A.Y ) * FWidth + ( iCell.X - FArea.A.X );
  Exit( True );
end;

procedure TDecalStore.Uncount( const aDecal : TDecal );
var iIndex : Integer;
begin
  if CountIndex( aDecal, iIndex ) then Dec( FCounts[ iIndex ] );
end;

procedure TDecalStore.Add( const aPosition : TVec2i; aSprite : DWord; aShowAt : QWord );
var iDecal : TDecal;
    iIndex : Integer;
begin
  // A full buffer drops its oldest decal.
  if FData.Size = FData.Capacity then Uncount( FData.Front );
  iDecal.Position := aPosition;
  iDecal.Sprite   := aSprite;
  iDecal.ShowAt   := aShowAt;
  iDecal.HideAt   := DecalNever;
  FData.PushBack( iDecal );
  if CountIndex( iDecal, iIndex ) then Inc( FCounts[ iIndex ] );
  FLastDue := Max( FLastDue, aShowAt );
end;

procedure TDecalStore.ClearCell( const aCoord : TCoord2D; aAt : QWord );
var i, iIndex : Integer;
    iDecal    : TDecal;
begin
  if not FArea.Contains( aCoord ) then Exit;
  iIndex := ( aCoord.Y - FArea.A.Y ) * FWidth + ( aCoord.X - FArea.A.X );
  if FCounts[ iIndex ] = 0 then Exit;
  for i := 0 to FData.Size - 1 do
  begin
    iDecal := FData[i];
    if ( iDecal.HideAt = DecalNever ) and ( CellOf( iDecal.Position ) = aCoord ) then
    begin
      iDecal.HideAt := aAt;
      FData[i] := iDecal;
    end;
  end;
  FCounts[ iIndex ] := 0;
  FNextHide := Min( FNextHide, aAt );
  FLastDue  := Max( FLastDue, aAt );
end;

procedure TDecalStore.DropHidden( aTime : QWord );
var iKept  : array of TDecal;
    iDecal : TDecal;
    iCount : Integer;
    i      : Integer;
begin
  iKept := nil;
  SetLength( iKept, FData.Size );
  iCount    := 0;
  FNextHide := DecalNever;
  for iDecal in FData do
    if iDecal.HideAt > aTime then
    begin
      iKept[ iCount ] := iDecal;
      Inc( iCount );
      FNextHide := Min( FNextHide, iDecal.HideAt );
    end;
  FData.Clear;
  for i := 0 to iCount - 1 do
    FData.PushBack( iKept[i] );
end;

procedure TDecalStore.Update( aTime : QWord );
begin
  if FNextHide <= aTime then DropHidden( aTime );
end;

procedure TDecalStore.Synchronize;
var i      : Integer;
    iDecal : TDecal;
begin
  // Every cleared decal goes, whenever its time.
  if FNextHide <> DecalNever then DropHidden( DecalNever - 1 );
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
  FNextHide := DecalNever;
  FLastDue  := 0;
end;

function TDecalStore.Pending( aTime : QWord ) : Boolean;
begin
  Exit( FLastDue > aTime );
end;

procedure TDecalStore.WriteToStream( aStream : TStream );
var iDecal : TDecal;
    iCount : DWord;
begin
  iCount := 0;
  for iDecal in FData do
    if iDecal.HideAt = DecalNever then Inc( iCount );
  aStream.WriteDWord( iCount );
  for iDecal in FData do
    if iDecal.HideAt = DecalNever then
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
