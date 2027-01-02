"""Deterministic Bottleneck reference for PR 329's unchanged native producer.

Owns only a small CPU FP32 source fixture, with identity and projected
shortcuts. It defines no WHIRL contract or optimizer policy. See
doc/AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md.
"""

import torch
import torch.fx


def residual_add(lhs, rhs):
    """Keep the residual edge explicit for the existing FX operator mapping."""
    return lhs + rhs


torch.fx.wrap("residual_add")


class Bottleneck(torch.nn.Module):
    """Reduce, convolve spatially, expand and merge with the original input."""

    def __init__(self, in_channels, width, stride=1):
        """Own a three-convolution path and a projection only when required."""
        super().__init__()
        out_channels = width * 4
        self.conv1 = torch.nn.Conv2d(in_channels, width, 1, bias=False)
        self.bn1 = torch.nn.BatchNorm2d(width)
        self.conv2 = torch.nn.Conv2d(
            width, width, 3, stride=stride, padding=1, bias=False
        )
        self.bn2 = torch.nn.BatchNorm2d(width)
        self.conv3 = torch.nn.Conv2d(width, out_channels, 1, bias=False)
        self.bn3 = torch.nn.BatchNorm2d(out_channels)
        self.relu = torch.nn.ReLU()
        self.downsample = None
        if stride != 1 or in_channels != out_channels:
            self.downsample = torch.nn.Sequential(
                torch.nn.Conv2d(
                    in_channels, out_channels, 1, stride=stride, bias=False
                ),
                torch.nn.BatchNorm2d(out_channels),
            )

    def forward(self, value):
        """Preserve the source input on the shortcut and merge after expansion."""
        identity = value if self.downsample is None else self.downsample(value)
        out = self.relu(self.bn1(self.conv1(value)))
        out = self.relu(self.bn2(self.conv2(out)))
        out = self.bn3(self.conv3(out))
        return self.relu(residual_add(out, identity))


class BottleneckReference(torch.nn.Module):
    """Two small inline blocks expose both shortcut cases to native capture."""

    def __init__(self):
        """Own test-only parameters; initialization is pinned by create_model."""
        super().__init__()
        self.blocks = torch.nn.Sequential(Bottleneck(8, 2), Bottleneck(8, 4, 2))
        self.pool = torch.nn.AdaptiveAvgPool2d((1, 1))
        self.flatten = torch.nn.Flatten(1)
        self.fc = torch.nn.Linear(16, 5)

    def forward(self, value):
        """Connect both blocks to a scalar-classification tensor result."""
        return self.fc(self.flatten(self.pool(self.blocks(value))))


def create_model():
    """Construct fixed CPU FP32 weights without perturbing the caller's RNG."""
    with torch.random.fork_rng(devices=[]):
        torch.manual_seed(329)
        return BottleneckReference().eval()


def open64_sample_inputs():
    """Return a nonrandom, nonuniform [1,8,8,8] FP32 input for repeatability."""
    return (torch.arange(512, dtype=torch.float32).reshape(1, 8, 8, 8) / 512,)
