use crate::error::Result;
use crate::shapes::{Fill, Shape, Stroke};

/// Trait that both GPU and PDF render backends must implement.
///
/// Adding a method here produces a compile error until both backends
/// handle it, ensuring new rendering features are never silently
/// missing from PDF export.
pub trait ShapeRenderer {
    fn draw_fills(&mut self, shape: &Shape, fills: &[Fill]) -> Result<()>;
    fn draw_strokes(&mut self, shape: &Shape, strokes: &[&Stroke]) -> Result<()>;
    fn draw_drop_shadows(&mut self, shape: &Shape) -> Result<()>;
    fn draw_fill_inner_shadows(&mut self, shape: &Shape) -> Result<()>;
    fn draw_stroke_inner_shadows(&mut self, shape: &Shape, stroke: &Stroke) -> Result<()>;
    fn draw_text(&mut self, shape: &Shape) -> Result<()>;
    fn draw_svg(&mut self, shape: &Shape) -> Result<()>;
    fn apply_blur_layer(&mut self, shape: &Shape) -> bool;
    fn restore_blur_layer(&mut self);
}
