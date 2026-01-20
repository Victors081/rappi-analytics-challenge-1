# Rappi Order Acceptance Analysis Presentation

This is a Quarto + Reveal.js presentation for the Rappi Analytics Challenge 2025 - Part 1.

## Files

- `challenge1-presentation.qmd` - Main presentation file
- `custom.scss` - Rappi-branded theme (orange #FF441F, black, white)
- `PRESENTATION-README.md` - This file

## Quick Start

### 1. Prerequisites

Install Quarto if you haven't already:
```bash
# macOS (using Homebrew)
brew install --cask quarto

# Or download from https://quarto.org/docs/get-started/
```

### 2. Render the Presentation

```bash
cd briefs
quarto render challenge1-presentation.qmd
```

This will create an HTML file that you can open in your browser.

### 3. Preview with Live Reload

```bash
quarto preview challenge1-presentation.qmd
```

## Navigation

### Horizontal Slides (→)
Main business narrative - press **Right Arrow** or **Space**

### Vertical Slides (↓)
Technical deep-dives - press **Down Arrow**

The presentation uses `navigation-mode: vertical` which means:
- **Level 1 headings (#)** create horizontal slides (main flow)
- **Level 2 headings (##)** under each Level 1 create vertical slides (drill-downs)

## Key Features

### 1. Progressive Disclosure
- Main insights on horizontal slides
- Technical details on vertical slides
- Use fragments for step-by-step reveals

### 2. Presenter Mode
Press **'S'** to open speaker view with:
- Speaker notes
- Next slide preview
- Timer

### 3. Chalkboard
Press **'C'** to draw on slides (enabled in YAML)

### 4. Navigation Help
Press **'?'** to see keyboard shortcuts

## Customization Guide

### Add Your Data Visualizations

Replace the placeholder R code chunks:

```r
## Distance Impact

```{r}
#| echo: false
#| eval: true
#| fig-width: 10
#| fig-height: 6

library(ggplot2)
# Your actual visualization code here
ggplot(data, aes(x = distance_km, y = acceptance_rate)) +
  geom_point() +
  geom_smooth(method = "loess") +
  theme_minimal()
```
```

### Update Placeholder Text

Search for brackets `[...]` and replace with your actual data:
- `[X%]` - Replace with actual percentages
- `[n orders]` - Replace with sample size
- `[dates]` - Replace with time periods
- etc.

### Add Speaker Notes

Add notes under any slide that only you'll see in presenter mode:

```markdown
## Slide Title

Slide content here...

::: {.notes}
Remember to mention:
- Key point 1
- Don't forget about caveat X
- Transition to next topic
:::
```

### Customize Theme Colors

Edit `custom.scss` to change colors:

```scss
// Change Rappi orange
$rappi-orange: #FF441F;  // Change this hex code

// Or add new colors
$secondary-color: #0066CC;
```

## Slide Structure Reference

### Creating Horizontal Slides

```markdown
# Section Title (Horizontal)

## First Slide in Section

Content here...

## Second Slide in Section

More content...
```

### Creating Vertical Slides

```markdown
# Main Topic (Horizontal)

## Overview

Main business insight here...

## Technical Deep-Dive

Technical details here (appears below Overview as vertical slide)

## Even More Details

Additional technical content (appears below Deep-Dive)
```

### Using Columns

```markdown
::: {.columns}
::: {.column width="50%"}
Left column content
:::

::: {.column width="50%"}
Right column content
:::
:::
```

### Incremental Lists

```markdown
::: {.incremental}
- First point appears
- Then second
- Then third
:::
```

### Fragments

```markdown
::: {.fragment}
This appears when you advance
:::

::: {.fragment .highlight-red}
This appears and highlights in red
:::
```

### Custom Classes

```markdown
## Slide with Smaller Text {.smaller}

This slide will have smaller font size.
```

### Math Equations

```markdown
$$
\text{Price} = \text{Base} + (\beta_1 \times \text{Distance})
$$
```

## Tips for Your Presentation

### 1. Keep It Visual
- Replace R code chunks with actual visualizations
- Use large, clear charts
- Minimize text, maximize visuals

### 2. Two-Track Approach
- **Horizontal**: Tell the business story
- **Vertical**: Provide technical evidence
- Executives can skip verticals, data team can explore them

### 3. Progressive Disclosure
- Start with high-level insights
- Use fragments to build up arguments
- Technical details in vertical slides

### 4. Practice Navigation
- Know when to go vertical vs horizontal
- Use vertical slides only when asked
- Main flow should work without verticals

### 5. Timing
- Horizontal slides: ~20-25 slides = 20-30 min
- Vertical slides: optional drill-downs for Q&A
- Practice both "quick version" and "full version"

## Exporting

### PDF
```bash
quarto render challenge1-presentation.qmd --to pdf
```

### PowerPoint (requires Pandoc)
```bash
quarto render challenge1-presentation.qmd --to pptx
```

### Self-contained HTML
```bash
quarto render challenge1-presentation.qmd --self-contained
```

## Troubleshooting

### Preview not working?
- Make sure Quarto is installed: `quarto --version`
- Check that you're in the right directory: `pwd`

### Theme not applying?
- Ensure `custom.scss` is in the same directory
- Check YAML header references: `theme: [default, custom.scss]`

### R code not rendering?
- Make sure R is installed
- Install required packages: `install.packages(c("ggplot2", "dplyr"))`
- Set `eval: true` in code chunks you want to run

### Vertical slides not working?
- Check YAML has `navigation-mode: vertical`
- Verify you're using # for horizontal and ## for vertical under each #

## Resources

- **Quarto Docs**: https://quarto.org/docs/presentations/revealjs/
- **Reveal.js Docs**: https://revealjs.com/
- **Vertical Slides**: https://quarto.org/docs/presentations/revealjs/advanced.html

## Next Steps

1. **Add your data**: Replace all `[...]` placeholders
2. **Create visualizations**: Fill in R code chunks with actual plots
3. **Customize content**: Adjust text to match your findings
4. **Test navigation**: Preview and practice moving through slides
5. **Add speaker notes**: Include reminders and talking points
6. **Polish design**: Adjust colors/fonts in `custom.scss` if needed
7. **Practice**: Run through both horizontal-only and full versions

Good luck with your presentation!
