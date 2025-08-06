import torch
import torch.nn as nn
import torch.nn.functional as F

class MazeCNN(nn.Module):
    def __init__(self, input_channels=1, num_actions=4, map_size=(10,10)):
        super().__init__()
        H, W = map_size
        # Two convolutional layers
        self.conv1 = nn.Conv2d(input_channels, 32, kernel_size=3, padding=1)
        self.conv2 = nn.Conv2d(32, 64, kernel_size=3, padding=1)
        # Fully connected layers
        self.fc1 = nn.Linear(64 * H * W, 256)
        self.fc2 = nn.Linear(256, num_actions)

    def forward(self, x):
        # x: [B,1,H,W]
        x = F.relu(self.conv1(x))
        x = F.relu(self.conv2(x))
        x = x.view(x.size(0), -1)     # flatten
        x = F.relu(self.fc1(x))
        return self.fc2(x)            # [B,num_actions]

# Example of constructing and running:
if __name__ == "__main__":
    B, H, W = 1, 10, 10
    dummy_maze = torch.randint(0,2,(B,1,H,W), dtype=torch.float32)
    model = MazeCNN(input_channels=1, num_actions=4, map_size=(H,W))
    logits = model(dummy_maze)
    action = torch.argmax(logits, dim=1)
    print("Predicted move index:", action.item())
